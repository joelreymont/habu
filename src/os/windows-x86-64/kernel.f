\ kernel.f - the windows-x86-64 seam's root: what a windows-x86-64 kernel
\ object is built from. The seam's sys.f loads first, so its words are defined
\ before the shared x86-64 files that emit through them; then the shared boot,
\ the seam's boot.f, the shared startup and kernel-x64.f, the seam's OS row
\ groups, and the shared KERNEL, that orders the row groups.
HB-TARGET-WINDOWS? HB-TARGET-X86-64? and ?TARGET
require src/os/windows-x86-64/sys.f
require src/habu/boot-x64.f
require src/os/windows-x86-64/boot.f
require src/arch/x86-64/boot.f
require src/habu/kernel-x64.f
require src/os/windows-x86-64/rows.f
require src/arch/x86-64/kernel.f
