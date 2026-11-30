\ kernel.f - the linux-x86-64 seam's root: what a linux-x86-64 kernel object is
\ built from. The seam's sys.f loads first, so its words are defined before the
\ shared x86-64 kernel files that emit through them; kernel-x64.f and the shared
\ boot follow.
require src/os/linux-x86-64/sys.f
require src/habu/kernel-x64.f
require src/arch/x86-64/boot.f
