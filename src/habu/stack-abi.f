\ stack-abi.f - physical VM stack extents, shared by the runtime (rt.f), the
\ x86-64 kernel (kernel-x64.f) and the task library. Every VM stack is a
\ guarded mapping [base - PAGE-BYTES, base + CAP + PAGE-BYTES), so compiled
\ code carries no bounds check: an overflow or underflow faults and
\ src/habu/crash.f reports `E-STACK-BOUNDS habu: stack bounds exceeded (<which>)
\ lr <hex>`, except a data-stack access below the base, thrown as the
\ underdepth reject.
package STACK-ABI
public

\ The live data-stack allocation changes when a closed text, a loaded file or a task
\ starts, and at unwind.
$1D0 constant BASE-CELL
$47E8 constant CAP-CELL

\ The guard granule. It is the MAXIMUM arm64 page a supported target can boot
\ with (64 KiB), not this host's 16 KiB: a guard smaller than the running page
\ size is not a separate page at all and the protection silently disappears,
\ while a guard larger than it is still a whole number of real pages.
$10000 constant PAGE-BYTES

\ Boot data stack: one guarded page of cells (8192).
PAGE-BYTES constant BOOT-BYTES

\ User return stack and DO/LOOP frame stack: each its own mapping with its base in
\ a header cell, since the header has no room for a guard page. Cells and
\ mappings are per task, as DATA is (habu1.f task entry loads x20 from the TCB;
\ src/lib/task.f PREPARE maps a task's own pair).
$4800 constant RETURN-BASE-CELL
$4808 constant LOOP-BASE-CELL

\ The mapped capacity is the declared capacity: RETURN-CELLS and LOOP-FRAMES count
\ the mapping sizes in slots, or the guard page would sit past the declared bound
\ and an overflow would run into ordinary memory before faulting.
PAGE-BYTES constant RETURN-BYTES
RETURN-BYTES 8 / constant RETURN-CELLS
16 constant LOOP-FRAME-BYTES
PAGE-BYTES constant LOOP-BYTES
LOOP-BYTES LOOP-FRAME-BYTES / constant LOOP-FRAMES

\ The cells a catch frame saves past its first seven, as the catch began. On
\ x86-64 the four CATCH-HOMES cells, arm64's x21 to x24, stay unused.
$38 constant CATCH-PEND
$40 constant CATCH-BASE
$48 constant CATCH-CAP
$50 constant CATCH-BUSY
$58 constant CATCH-ACTIVE
$60 constant CATCH-IDX                \ x25 or r12, the innermost loop index
$68 constant CATCH-FP                 \ x29 or rbp, the frame record's link
$70 constant CATCH-HOMES              \ four cells
\ CATCH-HOMES plus ENGINE-GPR:A64-HOMES cells, which test/kernel-homes.f holds
\ together: the start-up loads this file before layout.f (src/habu/boot-files.f).
$90 constant CATCH-BYTES

\ A frame record is the caller's record then the return address, x29 or rbp
\ pointing at it.
8 constant RECORD-LR

\ THE MACHINE STACK IS THE OS THREAD'S OWN, so its guard is the kernel's and its
\ overflow faults with sp at or in that guard, where the kernel cannot build a
\ signal frame. Every thread that runs Habu code therefore carves SIGNAL-BYTES
\ off its machine stack just below its entry's frame and registers them with
\ sigaltstack before it runs any (src/habu/crash.f C-SIGNAL-STACK, its x86-64
\ twin src/os/linux-x86-64/boot.f SIGNAL-STACK,): the crash handler is installed
\ SA_ONSTACK and runs there. Windows keeps them for its vectored handler with
\ SetThreadStackGuarantee instead. A fault whose address lies within MACHINE-REACH
\ of the interrupted sp, either side, is that overflow: the faulting access
\ lies within one frame of sp, below it when the access itself moves sp (a
\ push, a pre-indexed store) and above it when sp moved first. A frame wider
\ than MACHINE-REACH that faults farther from sp is a memory fault.
$10000 constant SIGNAL-BYTES
$10000 constant MACHINE-REACH

;package
