\ driver-io.f - writes a build's image file, executable. It reaches MBUF, so a
\ booted engine cannot load it.

require src/lib/fs.f
require src/lib/fs-mutate.f
require src/os/image-bytes.f
using IMAGE-BYTES

package DRIVER
public
: DRV-WRITE-IMAGE ( img str -- ) {: phase path:str :}
   phase IMG-DROP
   path MBUF MLEN@ >str FS:WRITE-ALL
   path FS:CHMOD-X ;
;package
;using
