\ fs-atomic-faults.f - atomic writes under host failures a preloaded shim makes.
\ A directory fsync the host accepted fails with EIO: the file's sync passes,
\ the rename lands and the reopened directory's sync fails, so the write is
\ E-FS-SYNC, the target holding the new bytes; FS:SYNC-DIR is E-FS-SYNC too.
\ renameat2 fails with EINVAL, as
\ on NFS: a claim of a free name is E-FS-IO, the name free and no sibling left,
\ and FS:ATOMIC-CREATE-FILES publishes none of its group's names. Only an
\ exchange passes, its syncs failing: FS:EXCHANGE-SYNCED is E-FS-SYNC.
\ With ATOMIC_FAIL_FILE set a regular file's fsync fails with EIO too, so each
\ write that syncs is E-FS-IO before its rename and its file keeps its old
\ bytes and FS:ATOMIC-CREATE-FILES publishes none of its group's names, while
\ FS:PUBLISH-CACHED, which syncs nothing, renames both files of its group of
\ two over their targets; and an exchange fails too, FS:EXCHANGE-SYNCED E-FS-IO.
\ A second child turns one fault at a time on for a staged write or a reclaim:
\ a stage directory or the effective user is another's, or the disk is full.
\ A third asks WEB-SESSION:END again after a removal whose directory fsync
\ failed: 500 while no file stands and that fsync, or the directory's open,
\ still fails, and success once it passes. A fourth ENDs a session nobody holds
\ while that fsync would fail: success, since END makes none. A fifth signs in
\ against TEST-ISSUER and counts directory fsyncs: a sign-in that sweeps two idle
\ sessions makes one more than a sign-in that sweeps none. A sixth writes while
\ every rename and unlink fails, so each write keeps its sibling, named `.tmp-`
\ and the SHA-256 of its destination's resolved last name, and says so; one whose
\ sibling another process removed before the rename has nothing to say.
\ A seventh exchanges and renames names spelled with and without separators
\ after them: the directory of each is synced, the second too when the first's
\ sync fails.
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
CODEGEN:BUFFER END-PROG
CODEGEN:BUFFER KEY-PROG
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
variable KEYED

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

: E+ ( str -- )
   END-PROG CODEGEN:APPEND-STRING
   10 END-PROG CODEGEN:APPEND-BYTE ;

: K+ ( str -- )
   KEY-PROG CODEGEN:APPEND-STRING
   10 KEY-PROG CODEGEN:APPEND-BYTE ;

\ stage_fault turns one fault on: 1 gives the first directory fstat meets
\ another owner; 2 makes every geteuid another user, 3 only the second; 4
\ fails the create of a file named f, by path or descriptor, with ENOSPC; 5
\ lets a directory's fsync pass, 8 all but the first asked and 9 all but the
\ second; 6 fails a directory's open with EMFILE; 7 fails every renameat and
\ unlinkat with EIO; 10 removes the file a renameat is to move first.
\ stage_syncs is how many directory fsyncs were asked since stage_fault, and
\ stage_synced whether the directory path names was one.
: STAGE-SHIM ( -- )
   s" static int calls;" C+
   s" static ino_t first;" C+
   s" void stage_fault(int kind) { fault = kind; calls = 0; syncs = 0; }" C+
   s" int stage_syncs(void) { return syncs; }" C+
   s" int stage_synced(const char *path) {" C+
   s"    struct stat st;" C+
   s"    if (stat(path, &st) != 0) return -1;" C+
   s"    for (int i = 0; i < syncs && i < 16; i++)" C+
   s"       if (synced[i] == st.st_ino) return 1;" C+
   s"    return 0; }" C+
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
   s"    if (fault == 6 && (flags & O_DIRECTORY)) {" C+
   s"       errno = EMFILE; return -1; }" C+
   s"    return real(dir, path, flags, mode); }" C+
   s" int openat(int dir, const char *path, int flags, ...) {" C+
   s"    va_list ap; va_start(ap, flags);" C+
   s"    mode_t mode = va_arg(ap, mode_t); va_end(ap);" C+
   s"    return open_mode(dir, path, flags, mode); }" C+
   s" int open(const char *path, int flags, ...) {" C+
   s"    va_list ap; va_start(ap, flags);" C+
   s"    mode_t mode = va_arg(ap, mode_t); va_end(ap);" C+
   s"    return open_mode(AT_FDCWD, path, flags, mode); }" C+
   s" int renameat(int from, const char *old, int to, const char *new) {" C+
   s"    int (*real)(int, const char *, int, const char *) =" C+
   s"       (int (*)(int, const char *, int, const char *))" C+
   S\"          dlsym(RTLD_NEXT, \"renameat\");" C+
   s"    if (fault == 7) { errno = EIO; return -1; }" C+
   s"    if (fault == 10) unlinkat(from, old, 0);" C+
   s"    return real(from, old, to, new); }" C+
   s" int unlinkat(int dir, const char *path, int flags) {" C+
   s"    int (*real)(int, const char *, int) =" C+
   s"       (int (*)(int, const char *, int))dlsym(RTLD_NEXT," C+
   S\"          \"unlinkat\");" C+
   s"    if (fault == 7) { errno = EIO; return -1; }" C+
   s"    return real(dir, path, flags); }" C+ ;

: SHIM-SOURCE ( -- )
   SHIM CODEGEN:RESET
   s" #define _GNU_SOURCE" C+
   s" #include <dlfcn.h>" C+
   s" #include <errno.h>" C+
   s" #include <fcntl.h>" C+
   s" #include <stdarg.h>" C+
   s" #include <stdio.h>" C+
   s" #include <stdlib.h>" C+
   s" #include <string.h>" C+
   s" #include <sys/stat.h>" C+
   s" #include <unistd.h>" C+
   s" static int fault;" C+
   s" static int syncs;" C+
   s" static ino_t synced[16];" C+
   s" int fsync(int fd) {" C+
   s"    int (*real)(int) =" C+
   S\"       (int (*)(int))dlsym(RTLD_NEXT, \"fsync\");" C+
   s"    int rc = real(fd);" C+
   s"    struct stat st;" C+
   s"    if (rc != 0 || fstat(fd, &st) != 0) return rc;" C+
   s"    if (S_ISDIR(st.st_mode)) {" C+
   s"       if (syncs < 16) synced[syncs] = st.st_ino;" C+
   s"       syncs++; }" C+
   s"    int pass = fault == 5 || (fault == 8 && syncs != 1) ||" C+
   s"       (fault == 9 && syncs != 2);" C+
   s"    if ((S_ISDIR(st.st_mode) && !pass) ||" C+
   S\"        (S_ISREG(st.st_mode) && getenv(\"ATOMIC_FAIL_FILE\"))) {" C+
   s"       errno = EIO; return -1; }" C+
   s"    return rc; }" C+
   s" int renameat2(int olddirfd, const char *oldpath, int newdirfd," C+
   s"               const char *newpath, unsigned int flags) {" C+
   s"    int (*real)(int, const char *, int, const char *, unsigned int) =" C+
   s"       (int (*)(int, const char *, int, const char *, unsigned int))" C+
   S\"          dlsym(RTLD_NEXT, \"renameat2\");" C+
   S\"    if (flags == RENAME_EXCHANGE && !getenv(\"ATOMIC_FAIL_FILE\"))" C+
   s"       return real(olddirfd, oldpath, newdirfd, newpath, flags);" C+
   s"    errno = EINVAL; return -1; }" C+
   STAGE-SHIM ;

\ The child prints a pair of lines per call (write, claim, staged, cached, create,
\ publish, sync, exchange): the code it threw, then FS:ERRNO.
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
   s"    g VEC:DELETE" P+
   S\"    s\" ATOMIC_DIR\" GETENV drop {: r :}" P+
   s"    [: r FS:SYNC-DIR ;] catch SHOW" P+
   s"    [: pa pb FS:EXCHANGE-SYNCED ;] catch SHOW ;" P+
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

: END-SERVER ( -- )
   s" require src/lib/string.f" E+
   s" require src/lib/fmt.f" E+
   s" require src/lib/fs.f" E+
   s" require src/lib/fs-mutate.f" E+
   s" require src/lib/vector.f" E+
   s" require src/lib/heap.f" E+
   s" require src/lib/ffi-abi.f" E+
   s" require src/lib/net/curl.f" E+
   s" require src/lib/net/http.f" E+
   s" require src/lib/net/http-request.f" E+
   s" require src/lib/net/http-response.f" E+
   s" require src/lib/net/http-router.f" E+
   s" require src/lib/net/bearer.f" E+
   s" require src/lib/net/web-session.f" E+
   s" PROCESS-SYMBOLS" E+
   s" FUNCTION: FAULT stage_fault ( n -- ) ;FUNCTION" E+
   s" TYPED-VARIABLE CFG HTTP:config" E+
   s" TYPED-VARIABLE SIGN-IN WEB-SESSION:config" E+
   s" create STORE PATH-CAP allot   variable STORE-U" E+
   s" create FILE PATH-CAP allot" E+
   s" : STORE$ ( -- str ) STORE STORE-U @ >str ;" E+
   s" : STORE-FILE ( -- )" E+
   S\"    STORE$ s\" 0f007385b6f9d4b7eeb2748605afe1a984a0a3bfa3f014d09e2a784ce9e5cd1a\"" E+
   S\"    FILE FS:JOIN-PATH FILE swap >str s\" sealed\" FS:WRITE-ALL ;" E+
   s" : END-ROUTE ( HTTP:request HTTP:response -- )" E+
   s"    {: asked:HTTP:request answer:HTTP:response :}" E+
   s"    asked answer WEB-SESSION:END 0= if exit then" E+
   s"    answer 204 HTTP:STATUS! ;" E+
   s" : SERVE ( -- )" E+
   S\"    s\" ATOMIC_DIR\" GETENV drop s\" sessions\" STORE FS:JOIN-PATH STORE-U !" E+
   S\"    s\" GET\" s\" /end\" [: END-ROUTE ;] HTTP:ROUTE" E+
   S\"    s\" http://127.0.0.1:1\" s\" api\" s\" http://127.0.0.1:1/keys\" BEARER:ISSUER!" E+
   S\"    s\" http://127.0.0.1:1/token\" s\" app\" s\" secret\" BEARER:CLIENT!" E+
   S\"    s\" http://127.0.0.1:1/authorize\" SIGN-IN WEB--SESSION-CONFIG:AUTHORIZE !" E+
   S\"    s\" http://127.0.0.1:1/callback\" SIGN-IN WEB--SESSION-CONFIG:REDIRECT !" E+
   S\"    s\" \" SIGN-IN WEB--SESSION-CONFIG:SCOPE !" E+
   s"    $7FFFFFFF >MS SIGN-IN WEB--SESSION-CONFIG:IDLE !" E+
   s"    STORE$ SIGN-IN WEB--SESSION-CONFIG:STORE !" E+
   S\"    s\" fs-atomic-faults-key-0123456789!\" SIGN-IN WEB--SESSION-CONFIG:KEY !" E+
   s"    5 FAULT SIGN-IN WEB-SESSION:START" E+
   s"    $7F000001 CFG HTTP-CONFIG:ADDRESS !" E+
   s"    0 CFG HTTP-CONFIG:PORT !" E+
   s"    $7FFFFFFF >MS CFG HTTP-CONFIG:IDLE !" E+
   s"    CFG HTTP:START ;" E+ ;

\ ASKED gets the URL with the Cookie line: the status, or a negative number, the
\ reply's body, then its head, in the vector.
: END-CLIENT ( -- )
   s" : OK ( CURL:status -- )" E+
   s"    MATCH CURL:status" E+
   s"       ok OF ENDOF" E+
   s"       failed OF drop E-FS-IO throw ENDOF" E+
   s"    ;MATCH ;" E+
   s" : HANDLE ( -- CURL:handle )" E+
   s"    CURL:INIT MATCH CURL:init-result" E+
   s"       ready OF ENDOF" E+
   s"       failed OF drop CURL:EMPTY-HANDLE ENDOF" E+
   s"    ;MATCH ;" E+
   s" : URL$ ( -- str )" E+
   S\"    SB-RESET s\" http://127.0.0.1:\" SB-APPEND HTTP:PORT FMT:SB-U" E+
   S\"    s\" /end\" SB-APPEND SB$ ;" E+
   s" : ASKED ( str str ^VEC:vector<u8> -- n )" E+
   s"    {: url:str cookie:str reply:^ :}" E+
   s"    HANDLE {: h:CURL:handle :}" E+
   s"    h url CURL:URL! OK" E+
   s"    h cookie CURL:HEADER+ OK" E+
   s"    h $1000 >LEN reply CURL:PERFORM MATCH CURL:fetch-result" E+
   s"       response OF drop CURL:HTTP-STATUS>N h reply CURL:HEADERS ENDOF" E+
   s"       truncated OF drop drop -1 ENDOF" E+
   s"       failed OF drop -2 ENDOF" E+
   s"    ;MATCH" E+
   s"    h CURL:CLEANUP ;" E+ ;

\ The child serves, then runs the steps: STORE-FILE writes the file named by the
\ SHA-256 of the cookie's 43 `A`s; `n END-UNDER` asks WEB-SESSION:END for that
\ cookie under fault n and prints the status.
: END-SOURCE ( str -- )
   {: steps:str :}
   END-PROG CODEGEN:RESET
   END-SERVER
   END-CLIENT
   s" : END-UNDER ( n -- )" E+
   s"    FAULT HEAP:ALLOCATOR VEC:NEW-BYTES {: reply:^ :}" E+
   S\"    URL$ s\" Cookie: __Host-session=AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA\"" E+
   s"    reply ASKED FMT:INT$ type cr" E+
   s"    reply VEC:DELETE ;" E+
   s" : GO ( -- )" E+
   s"    SERVE" E+
   steps E+
   s"    HTTP:STOP ;" E+
   s" GO" E+ ;

\ ISSUER! names this server's URL and is rejected while HTTP serves, so SERVE
\ takes the port and SERVE-AGAIN serves on it, TEST-ISSUER's routes beside the
\ callback.
: SWEEP-SERVER ( -- )
   s" require src/lib/fs-list.f" E+
   s" require src/lib/net/test-issuer.f" E+
   s" require src/lib/net/test-bearer.f" E+
   s" FUNCTION: SYNCS stage_syncs ( -- n ) ;FUNCTION" E+
   s" variable PORT" E+
   s" : TEXT ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;" E+
   s" : AT ( str -- str )" E+
   s"    {: path:str :}" E+
   s"    TEXT {: url:^ :}" E+
   S\"    s\" http://127.0.0.1:\" url VEC:APPEND" E+
   s"    PORT @ FMT:INT$ url VEC:APPEND  path url VEC:APPEND" E+
   s"    url VEC:BYTES ;" E+
   s" : SERVE-AGAIN ( ms -- )" E+
   s"    SIGN-IN WEB--SESSION-CONFIG:IDLE !" E+
   s"    HTTP:ROUTES-RESET TEST-ISSUER:ROUTES" E+
   s"    SIGN-IN WEB-SESSION:START" E+
   s"    PORT @ CFG HTTP-CONFIG:PORT !" E+
   s"    CFG HTTP:START ;" E+
   s" : ISSUING ( -- )" E+
   s"    SERVE HTTP:PORT PORT ! HTTP:STOP" E+
   s"    TEST-BEARER:NO-BOUNDS" E+
   S\"    s\" app\" s\" secret\" s\" \" TEST-ISSUER:CLIENT+" E+
   S\"    s\" \" AT s\" api\" s\" /keys\" AT BEARER:ISSUER!" E+
   S\"    s\" /token\" AT s\" app\" s\" secret\" BEARER:CLIENT!" E+
   S\"    s\" /callback\" AT SIGN-IN WEB--SESSION-CONFIG:REDIRECT !" E+
   s"    $7FFFFFFF >MS SERVE-AGAIN ;" E+ ;

\ The attempt's verifier is 43 `A`s and its challenge, also its nonce, their
\ SHA-256 in base64url. CALLBACK is the URL TEST-ISSUER sends that attempt back
\ to, whose code redeems more than once; SIGNED asks it and prints the status and
\ the directory fsyncs it made.
: SWEEP-CLIENT ( -- )
   s" : LOCATION+ ( str ^VEC:vector<u8> -- )" E+
   s"    {: line:str url:^ :}" E+
   S\"    line s\" Location: \" STR:STARTS-WITH? 0= if exit then" E+
   s"    line 10 line STR:LEN 11 - STR:SLICE url VEC:APPEND ;" E+
   s" : AUTHORIZE$ ( -- str )" E+
   s"    TEXT {: url:^ :}" E+
   S\"    s\" /authorize?response_type=code&client_id=app&scope=openid%20offline_access\"" E+
   s"    AT url VEC:APPEND" E+
   S\"    s\" &code_challenge_method=S256&code_challenge=\" url VEC:APPEND" E+
   S\"    s\" DwBzhbb51LfusnSGBa_hqYSgo7-j8BTQnip4TOnlzRo\" url VEC:APPEND" E+
   S\"    s\" &nonce=DwBzhbb51LfusnSGBa_hqYSgo7-j8BTQnip4TOnlzRo\" url VEC:APPEND" E+
   S\"    s\" &state=DwBzhbb51LfusnSGBa_hqYSgo7-j8BTQnip4TOnlzRo.Lw\" url VEC:APPEND" E+
   S\"    s\" &redirect_uri=\" url VEC:APPEND  s\" /callback\" AT url VEC:APPEND" E+
   s"    url VEC:BYTES ;" E+
   s" : COOKIE$ ( -- str )" E+
   s"    TEXT {: line:^ :}" E+
   S\"    s\" Cookie: __Host-signin-DwBzhbb51LfusnSGBa_hqYSgo7-j8BTQnip4TOnlzRo\"" E+
   s"    line VEC:APPEND" E+
   S\"    s\" =AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA\" line VEC:APPEND" E+
   s"    line VEC:BYTES ;" E+
   s" : CALLBACK ( -- str )" E+
   s"    TEXT TEXT {: url:^ reply:^ :}" E+
   s"    AUTHORIZE$ COOKIE$ reply ASKED drop" E+
   s"    reply VEC:BYTES 10 [: url LOCATION+ ;] STR:EACH-SPLIT" E+
   s"    url VEC:BYTES ;" E+
   s" : SIGNED ( str -- )" E+
   s"    5 FAULT COOKIE$ TEXT ASKED FMT:INT$ type cr" E+
   s"    SYNCS FMT:INT$ type cr ;" E+ ;

\ Two sessions signed in, then read by a START whose idle is 1 ms and idle
\ before a third sign-in; the length of the store's names last.
: SWEEP-SOURCE ( -- )
   END-PROG CODEGEN:RESET
   END-SERVER
   END-CLIENT
   SWEEP-SERVER
   SWEEP-CLIENT
   s" create NAMES $1000 allot" E+
   s" : GO ( -- )" E+
   s"    ISSUING CALLBACK {: url:str :}" E+
   s"    url SIGNED url SIGNED" E+
   s"    HTTP:STOP 1 >MS SERVE-AGAIN" E+
   s"    mono-ns 1000000 + {: past:n :} begin mono-ns past > until" E+
   s"    url SIGNED" E+
   s"    HTTP:STOP" E+
   s"    STORE$ NAMES $1000 FS-LIST:NAMES FMT:INT$ type cr ;" E+
   s" GO" E+ ;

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

: SYNC-WANT+ ( -- )
   E-FS-SYNC FMT:SB-INT 10 SB-APPEND-C
   EIO FMT:SB-INT 10 SB-APPEND-C ;
: EXCHANGE-WANT+ ( -- )
   E-FS-IO FMT:SB-INT 10 SB-APPEND-C
   EINVAL FMT:SB-INT 10 SB-APPEND-C ;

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
   SYNC-WANT+ SYNC-WANT+
   SB$ ;

: FILE-WANT$ ( -- str )
   SB-RESET
   5 0 ?do
      E-FS-IO FMT:SB-INT 10 SB-APPEND-C
      EIO FMT:SB-INT 10 SB-APPEND-C
   loop
   0 FMT:SB-INT 10 SB-APPEND-C
   0 FMT:SB-INT 10 SB-APPEND-C
   SYNC-WANT+ EXCHANGE-WANT+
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
   s" write E-FS-SYNC, EIO; claim E-FS-IO, EINVAL; staged E-FS-SYNC, EIO; cached 0, 0; create E-FS-IO, EINVAL; publish 0, 0; sync E-FS-SYNC, EIO; exchange E-FS-SYNC, EIO"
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
   s" a file fsync's EIO: write, claim, staged, cached, create E-FS-IO, EIO; publish 0, 0; sync E-FS-SYNC, EIO; exchange E-FS-IO, EINVAL"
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
   s" ... and both targets of the group hold its bytes" T-LABEL
   PUB-A$ GOT IO-CAP FS:READ-ALL {: pau:n :}
   GOT pau >str s" group bytes" T$=
   PUB-B$ GOT IO-CAP FS:READ-ALL {: pbu:n :}
   GOT pbu >str s" group bytes" T$=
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

\ The child writes plain/out, then link/alias, a final symlink to target, under
\ fault 7, and gone/out under fault 10, and prints each write's code and
\ FS:ERRNO.
: KEY-SOURCE ( -- )
   KEY-PROG CODEGEN:RESET
   s" require src/lib/fs-mutate.f" K+
   s" require src/lib/fmt.f" K+
   s" require src/lib/ffi-abi.f" K+
   s" PROCESS-SYMBOLS" K+
   s" FUNCTION: FAULT stage_fault ( n -- ) ;FUNCTION" K+
   s" create PATH PATH-CAP allot" K+
   s" : KEPT ( str n -- ) {: name:str kind:n :}" K+
   S\"    s\" ATOMIC_DIR\" GETENV drop name PATH FS:JOIN-PATH" K+
   s"    PATH swap >str {: path:str :}" K+
   s"    kind FAULT" K+
   S\"    [: path s\" new bytes\" FS:ATOMIC-WRITE-FILE ;] catch" K+
   s"    FS:ERRNO {: code:n e:n :}" K+
   s"    0 FAULT" K+
   s"    code FMT:INT$ type cr" K+
   s"    e FMT:INT$ type cr ;" K+
   S\" s\" plain/out\" 7 KEPT" K+
   S\" s\" link/alias\" 7 KEPT" K+
   S\" s\" gone/out\" 10 KEPT" K+ ;

: KEY-FIXTURE ( -- )
   s" plain" IN-ROOT$ FS:MAKE-DIR
   s" link" IN-ROOT$ FS:MAKE-DIR
   s" link/target" IN-ROOT$ s" old bytes" FS:WRITE-ALL
   s" target" s" link/alias" IN-ROOT$ FS:MAKE-SYMLINK
   s" gone" IN-ROOT$ FS:MAKE-DIR
   s" gone/out" IN-ROOT$ s" old bytes" FS:WRITE-ALL ;

: KEY-WANT$ ( -- str )
   SB-RESET
   2 0 ?do
      E-FS-IO FMT:SB-INT 10 SB-APPEND-C
      EIO FMT:SB-INT 10 SB-APPEND-C
   loop
   E-FS-IO FMT:SB-INT 10 SB-APPEND-C
   FS:ENOENT FMT:SB-INT 10 SB-APPEND-C
   SB$ ;

: SEE-SIBLING ( str str -- ) {: name:str want:str :}
   name s" .tmp-" STR:STARTS-WITH? 0= if exit then
   1 SIBLINGS +!
   name want STR:STARTS-WITH? if 1 KEYED +! then ;

\ How many siblings directory name holds in the root, and how many of them
\ begin with want.
: KEYED-IN ( str str -- n n ) {: name:str want:str :}
   0 SIBLINGS !  0 KEYED !
   name IN-ROOT$ [: want SEE-SIBLING ;] FS-LIST:EACH
   SIBLINGS @ KEYED @ ;

\ The keys are the SHA-256 of out and of target in lowercase hex.
: KEY-CASE ( -- )
   KEY-SOURCE
   KEY-FIXTURE
   KEY-PROG CODEGEN:CONTENTS false RUN {: outu:n erru:n rc:n :}
   OUT outu >str {: out:str :}
   out KEY-WANT$ STR:= 0= rc 0 <> or if ERR erru >str type cr then
   s" writes whose rename and cleanup fail: E-FS-IO, EIO each; one whose sibling is gone: E-FS-IO, ENOENT" T-LABEL
   out KEY-WANT$ T$=
   s" ... and each cleanup that failed is told, that of a sibling gone is not" T-LABEL
   ERR erru >str {: said:str :}
   said s" : atomic replacement cleanup failed, errno 5" STR:COUNT-SUB 2 T=
   said s" cleanup" STR:COUNT-SUB 2 T=
   s" ... and gone/out holds its old bytes, beside no sibling" T-LABEL
   s" gone/out" IN-ROOT$ HOLDS-OLD
   s" gone" s" .tmp-" KEYED-IN 0 T= 0 T=
   s" the child engine exits cleanly" T-LABEL
   rc 0 T=
   s" ... and plain/out's one sibling is keyed by out" T-LABEL
   s" plain"
   s" .tmp-762069bc07a6e1b5df123a5ae7bd91c10daa04694fbaa17fba0cd6a8dcce8f22-"
   KEYED-IN 1 T= 1 T=
   s" ... and link/alias's one sibling is keyed by target, not alias" T-LABEL
   s" link"
   s" .tmp-34a04005bcaf206eec990bd9637d9fdb6725e0a0c0d4aebf003f17f4c956eb5c-"
   KEYED-IN 1 T= 1 T= ;

\ END-PROG's output is the text.
: PRINTS ( str str -- )
   {: want:str label:str :}
   END-PROG CODEGEN:CONTENTS false RUN {: outu:n erru:n rc:n :}
   OUT outu >str {: out:str :}
   out want STR:= 0= rc 0 <> or if ERR erru >str type cr then
   label T-LABEL
   out want T$=
   s" the child engine exits cleanly" T-LABEL
   rc 0 T= ;

: END-CASE ( str str str -- )
   {: steps:str want:str label:str :}
   steps END-SOURCE
   want label PRINTS ;

: END-FAULTS-CASE ( -- )
   s" STORE-FILE 0 END-UNDER 0 END-UNDER 6 END-UNDER 5 END-UNDER"
   S\" 500\n500\n500\n204\n"
   s" END is 500 until the removal, the file absent or not, is synced, then 204"
   END-CASE ;

: END-UNKNOWN-CASE ( -- )
   s" 0 END-UNDER"
   S\" 204\n"
   s" END of a session nobody holds syncs no directory"
   END-CASE ;

\ The child, in p, swaps its a with b of q beside it, each holding a file, and
\ renames that b: a line for the code, whether p was synced, whether q was, and
\ whether a now holds b's file, or c was synced.
: SYNCED-SOURCE ( -- )
   END-PROG CODEGEN:RESET
   s" require src/lib/fs-mutate.f" E+
   s" require src/lib/fmt.f" E+
   s" require src/lib/ffi-abi.f" E+
   s" PROCESS-SYMBOLS" E+
   s" FUNCTION: FAULT stage_fault ( n -- ) ;FUNCTION" E+
   s" FUNCTION: SYNCED stage_synced ( ^u8 -- i32 ) ;FUNCTION" E+
   s" FUNCTION: ENTER chdir ( ^u8 -- i32 ) ;FUNCTION" E+
   s" create PATH PATH-CAP allot" E+
   s" : SAY ( n -- ) FMT:INT$ type cr ;" E+
   s" : SYNCED? ( str -- ) FS:>PATHZ SYNCED SAY ;" E+
   s" : START ( -- )" E+
   S\"    s\" ATOMIC_DIR\" GETENV drop s\" p\" PATH FS:JOIN-PATH" E+
   s"    PATH swap >str FS:>PATHZ ENTER SAY ;" E+
   s" : BOTH ( n -- )" E+
   S\"    SAY s\" .\" SYNCED? s\" ../q\" SYNCED? ;" E+
   s" : TRADE ( str str n -- ) {: a:str b:str kind:n :}" E+
   s"    kind FAULT [: a b FS:EXCHANGE-SYNCED ;] catch BOTH" E+
   S\"    s\" a/of-b\" FS:EXISTS? if 1 else 0 then SAY ;" E+
   s" : MOVE ( str str -- ) {: from:str to:str :}" E+
   s"    5 FAULT [: from to FS:RENAME-SYNCED ;] catch BOTH" E+
   S\"    s\" ../q/c\" SYNCED? ;" E+
   s" START" E+
   S\" s\" a\" s\" ../q/b\" 5 TRADE" E+
   S\" s\" a/\" s\" ../q/b//\" 5 TRADE" E+
   S\" s\" ./a\" s\" ../q/b\" 8 TRADE" E+
   S\" s\" a\" s\" ../q/b/\" 9 TRADE" E+
   S\" s\" ../q/b\" s\" ../q/c//\" MOVE" E+ ;
: SYNCED-FIXTURE ( -- )
   s" p" IN-ROOT$ FS:MAKE-DIR  s" p/a" IN-ROOT$ FS:MAKE-DIR
   s" q" IN-ROOT$ FS:MAKE-DIR  s" q/b" IN-ROOT$ FS:MAKE-DIR
   s" q/b/of-b" IN-ROOT$ s" b" FS:WRITE-ALL ;
: SYNCED-WANT$ ( -- str )
   SB-RESET
   S\" 0\n0\n1\n1\n1\n0\n1\n1\n0\n" SB-APPEND
   E-FS-SYNC FMT:SB-INT  S\" \n1\n1\n1\n" SB-APPEND
   E-FS-SYNC FMT:SB-INT  S\" \n1\n1\n0\n" SB-APPEND
   S\" 0\n0\n1\n0\n" SB-APPEND
   SB$ ;
: SYNCED-CASE ( -- )
   SYNCED-SOURCE SYNCED-FIXTURE
   SYNCED-WANT$ s" an exchange syncs the directory of each name, a rename its target's"
   PRINTS ;

: SWEEP-CASE ( -- )
   SWEEP-SOURCE
   S\" 302\n1\n302\n1\n302\n2\n64\n"
   s" a sign-in syncs the store once for its file and once for two swept ones"
   PRINTS ;

public

: ATOMIC-FAULTS-TEST-MAIN ( -- )
   T-RESET
   SETUP
   FAULTS-CASE
   FILE-FAULTS-CASE
   STAGE-FAULTS-CASE
   END-FAULTS-CASE
   END-UNKNOWN-CASE
   SWEEP-CASE
   KEY-CASE
   SYNCED-CASE
   FS:CLEANUP-RUN
   T-REPORT
   s" fs-atomic-faults: ok" type cr ;

;package

ATOMIC-FAULTS-TEST:ATOMIC-FAULTS-TEST-MAIN
