# src/os — target seams

`linux/`, `macos/`, `windows/` and `wasm/` each hold the OS's `target.f` (its
flags, name and path capacity); `src/arch/<arch>/target.f` holds the
architecture's.
`linux/` (linux-aarch64), `linux-x86-64/` and `macos/` (macos-aarch64) hold
the same seam file set under the same word names, so a builder selects a seam
instead of branching: `sys.f` (syscalls), `proc-watch.f` and
`proc-control.f`. `windows-x86-64/` builds programs, not an engine: it holds
`sys.f` (KERNEL32 calls under the Linux seam's names), `boot.f`, `rows.f` and
`kernel.f` as `linux-x86-64/` does, and no process files.
The file writers and signers are `linux/elf.f`/`linux/sign.f`, which both Linux
targets use, `macos/macho.f`/`macos/sign2.f`, and `windows-x86-64/pe.f`, which
signs nothing; hb loads all three and the link picks one by the target's file
format (`src/habu/link-data.f` EMIT-IMAGE).
Layout: `macos/layout.f`; both Linux targets and Windows load `fixed-layout.f`,
package FIXED-LAYOUT, and `fixed-host-layout.f`, its bare copies. `wasm/`
holds only `target.f` and `layout.f`: a Wasm module has no OS seam.

Shared: `env-base.f` (argv, envp), `script-argv.f` (`--load` arguments),
`image-bytes.f` (image byte cursor), `import-names.f` (the import names an
image writer is given), `linux-flags.f` (the BSD-to-Linux open and mmap flag
bits both Linux `sys.f` files translate). Selection fails closed
(`docs/xcomp.md` "Porting").
