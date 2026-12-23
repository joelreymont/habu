# src/os — OSes and target seams

An OS directory, `src/os/<os>/`, holds the OS's facts: `linux/`, `macos/`,
`windows/` and `wasm/` each hold its `target.f` (its flags, name and path
capacity), and the program file writer and signer: `linux/elf.f` and
`linux/sign.f`, `macos/macho.f` and `macos/sign2.f`, and `windows/pe.f`, which
signs nothing; hb loads all three and the link picks one by the target's file
format (`src/habu/link-data.f` EMIT-IMAGE). `src/arch/<arch>/target.f` holds
the architecture's.
A seam directory, `src/os/<os>-<arch>/`, carries its target's name and holds
the OS calls written in that architecture's instructions. `linux-aarch64/`,
`linux-x86-64/` and `macos-aarch64/` each hold `sys.f` (syscalls),
`proc-watch.f` and `proc-control.f` under the same word names, so a builder
selects a seam instead of branching. The x86-64 seams also hold `boot.f`,
`rows.f` and `kernel.f`, and `linux-x86-64/` `fault-frame.f`; arm64's builder
still branches on the OS inline (dot habu-arm64-s-os-3548b268).
`windows-x86-64/` holds `sys.f` (KERNEL32 calls under the Linux seam's names)
and no process files.
Layout: `macos/layout.f`; both Linux targets and Windows load `fixed-layout.f`,
package FIXED-LAYOUT, and `fixed-host-layout.f`, its bare copies. `wasm/`
holds only `target.f` and `layout.f`: a Wasm module has no OS seam.

Shared: `env-base.f` (argv, envp), `script-argv.f` (`--load` arguments),
`image-bytes.f` (image byte cursor), `import-names.f` (the import names an
image writer is given), `linux-flags.f` (the BSD-to-Linux open and mmap flag
bits both Linux `sys.f` files translate). Selection fails closed
(`docs/xcomp.md` "Porting").
