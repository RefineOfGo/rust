#[cfg(any(
    all(target_os = "linux", target_arch = "x86_64"),
    all(target_os = "linux", target_arch = "aarch64"),
    all(target_os = "macos", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64"),
))]
use crate::arch::asm;
use crate::intrinsics::abort;

/// ROG Stack Growing stub, the real implementation is in ROG runtime.
/// Known to the relevant LLVM passes.
///
/// This function takes exactly 1 argument, which is the stack limit
/// requirement, but it uses its own calling convention:
///
/// * x86_64  : passed in the `%r11` register
/// * aarch64 : passed in `X16` register
///
/// This is because the function is called within the prologue region,
/// registers are not spilled yet, so the choose of parameter registers
/// are rather limited, but there are some general guidelines:
///
/// 1. It cannot be any of the parameter registers:
///
///     * For x86_64 they are %rdi, %rsi, %rdx, %rcx, %r8, %r9, %r10, %rax
///     * For aarch64 they are X0-X7, and X8 for struct results
///
/// 2. It cannot be any of the callee-saved registers, otherwise it may
///    corrupt the caller's state:
///
///     * For x86_64 they are %rbx, %rbp, %rsp, %r12-r15
///     * For aarch64 they are X19-X30
///
/// 3. As for aarch64, the X18 register is specially reserved for platform
///    specific data, and should not be used by user code, so it's out.
///
/// So... There are only a few registers available for us to choose from,
/// let's see what we've got:
///
///     * x86_64  : %r11
///     * aarch64 : X9-X15, IP0(X16), IP1(X17)
///
/// There is only one choice left for x86_64, which is %r11. This is the
/// default "scratch register" defined in LLVM, and LLVM uses it to store
/// temporary values as well.
///
/// AArch64 provided us with two registers IP0 and IP1 specifically for this
/// kind of usage (actually it was intended to give the linker some free
/// registers to clobber, but anyway), so it's the most natural choice.
///
/// Also accessing TLS in AArch64 is not as straightforward as on x86_64, so
/// we also clobber X17 for the MRS instruction that reads from the TPIDR[RO]_EL0
/// register.
///
/// Also naturally, this function MUST preserve every register across the call
/// except the register said above, otherwise it may corrupt the program state.
///
/// Note that AArch64 does not save return address to stack, instead they use
/// a special register LR(X30) to store the return address. Branching to
/// another function clobbers LR. So under AArch64, LR will be saved before
/// calling this function, and that will be passed as an extra argument in X17.
///
/// As a side-effect of the unusual calling convention, this function MUST
/// implement in assembly, or at least a wrapper to the real function should.
#[no_split]
#[linkage = "weak"]
#[unsafe(no_mangle)]
extern "rog-cold" fn rog_morestack_abi() {
    abort();
}

/// Get the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub fn get_stack_limit() -> usize {
    unsafe {
        let mut limit: usize;
        asm!("mov {limit}, fs:-0x10", limit = out(reg) limit);
        limit
    }
}

/// Get the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "linux", target_arch = "aarch64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub fn get_stack_limit() -> usize {
    unsafe {
        let mut limit: usize;
        asm!(
            "mrs {tls}, tpidr_el0",
            "adrp {off}, :gottprel:rog_stack_limit",
            "ldr {off}, [{off}, :gottprel_lo12:rog_stack_limit]",
            "ldr {limit}, [{tls}, {off}]",
            tls = out(reg) _,
            off = out(reg) _,
            limit = out(reg) limit,
        );
        limit
    }
}

/// Get the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "macos", target_arch = "x86_64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub fn get_stack_limit() -> usize {
    unsafe {
        let mut limit: usize;
        asm!("mov {limit}, gs:0x30", limit = out(reg) limit);
        limit
    }
}

/// Get the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub fn get_stack_limit() -> usize {
    unsafe {
        let mut tls: *const usize;
        asm!("mrs {tls}, tpidrro_el0", tls = out(reg) tls);
        *tls.offset(6)
    }
}

/// Get the stack limit (lower boundary) of the current rog-routine.
#[cfg(not(any(
    all(target_os = "linux", target_arch = "x86_64"),
    all(target_os = "linux", target_arch = "aarch64"),
    all(target_os = "macos", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64"),
)))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub fn get_stack_limit() -> usize {
    0
}

/// Set the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[inline(always)]
pub unsafe fn set_stack_limit(limit: usize) {
    unsafe {
        asm!("mov fs:-0x10, {limit}", limit = in(reg) limit);
    }
}

/// Set the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "linux", target_arch = "aarch64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub unsafe fn set_stack_limit(limit: usize) {
    unsafe {
        asm!(
            "mrs {tls}, tpidr_el0",
            "adrp {off}, :gottprel:rog_stack_limit",
            "ldr {off}, [{off}, :gottprel_lo12:rog_stack_limit]",
            "str {limit}, [{tls}, {off}]",
            tls = out(reg) _,
            off = out(reg) _,
            limit = in(reg) limit,
        );
    }
}

/// Set the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "macos", target_arch = "x86_64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub unsafe fn set_stack_limit(limit: usize) {
    unsafe {
        asm!("mov gs:0x30, {limit}", limit = in(reg) limit);
    }
}

/// Set the stack limit (lower boundary) of the current rog-routine.
#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub unsafe fn set_stack_limit(limit: usize) {
    unsafe {
        let mut tls: *mut usize;
        asm!("mrs {tls}, tpidrro_el0", tls = out(reg) tls);
        *tls.offset(6) = limit
    }
}

/// Set the stack limit (lower boundary) of the current rog-routine.
#[cfg(not(any(
    all(target_os = "linux", target_arch = "x86_64"),
    all(target_os = "linux", target_arch = "aarch64"),
    all(target_os = "macos", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64"),
)))]
#[stable(feature = "rog", since = "1.0.0")]
#[no_split]
#[inline(always)]
pub unsafe fn set_stack_limit(_limit: usize) {}
