# IRONCLAD_TOOLCHAIN
# Checks the toolchain that builds Ironclad for the architecture and platform,
# with the flags that its project files build and link with, and sets
# LD_HAS_NO_PIE and LD_HAS_NO_RELAX_GP to whether the linker takes those
# flags. Where Ironclad has to be built without linker relaxation, the flags
# for that are added to CFLAGS, ADAFLAGS, and ASFLAGS.
AC_DEFUN([IRONCLAD_TOOLCHAIN], [
# Print the flags that a project file, the first argument, gives the variable
# named by the second for the architecture and platform, less those that
# configure fills in.
ironclad_gpr_flags() {
    $AWK -v arch="$host_cpu-$PLATFORM" -v name="$[2]" '
        /^ *when / { other = $[0] !~ "\"" arch "\"" }
        /end case/ { other = 0 }
        $[0] ~ "^ *" name " := " { flags = 1; next }
        /\);/ { flags = 0 }
        flags && !other && /^ *"-/ && !/@/ { gsub(/[[" ]]/, ""); sub(/,$/, ""); print }
    ' "$srcdir/gpr/$[1]"
}

# Those flags, and the ones among them that pick the architecture.
ironclad_cflags="$(ironclad_gpr_flags common.gpr.in Compiler_Flags)"
ironclad_ldflags="$(ironclad_gpr_flags ironclad.gpr.in Base_Link_Switches)"
ironclad_arch_flags=""
for ironclad_flag in $ironclad_cflags; do
    AS_CASE([$ironclad_flag], [-m64|-march=*|-mabi=*|-fcf-protection*],
        [ironclad_arch_flags="$ironclad_arch_flags $ironclad_flag"])
done
AS_IF([test -z "$ironclad_arch_flags" || test -z "$ironclad_ldflags"],
    [AC_MSG_ERROR([could not take the flags from the project files])])

TCH_TOOLCHAIN([CC], [CFLAGS], [], [LDFLAGS],
    [pick the architecture with --host, and a compiler for it with CC], [STRIP], [ELF])
TCH_COMPILER_VERSION([Ironclad], [12], [none])

AS_CASE([$host_cpu],
    [riscv64],
    [ironclad_macro="__riscv_xlen 64"
     # LLD 9 misaligns code that is left to linker relaxation to align.
     ironclad_lld=10
     # Some linkers misalign or do not link code that is left to linker
     # relaxation to align, so build without relaxation where the test link
     # finds that.
     ironclad_retry_flags="-Wa,-mno-relax -mno-relax"],
    [x86_64],
    [ironclad_macro="__x86_64__"
     ironclad_lld=""
     ironclad_retry_flags=""])
LD_HAS_NO_PIE="true"
LD_HAS_NO_RELAX_GP="false"
TCH_FLAGS([KERNEL], [Ironclad], [$host_cpu], [$host_cpu-unknown-none-elf], [$ironclad_macro],
    [$ironclad_arch_flags], [$ironclad_cflags], [$ironclad_ldflags], [
    TCH_LINKER([KERNEL], [$ironclad_lld])
    # Check if the linker supports -no-pie, as GNU ld before 2.37 either
    # rejects it or takes it for -n -o -pie. The linker is told as well, as the
    # compiler does not always pass it on.
    TCH_LINKER_HAS_FLAG([KERNEL], [-no-pie], [LD_HAS_NO_PIE="false"])
    # Keep linker relaxation away from gp, which nothing sets up, with the flag
    # GNU ld has from 2.41 on. Linkers without it only use gp if the script
    # defines __global_pointer$.
    AS_IF([test "x$host_cpu" = "xriscv64"], [
        LD_HAS_NO_RELAX_GP="true"
        TCH_LINKER_HAS_FLAG([KERNEL], [--no-relax-gp], [LD_HAS_NO_RELAX_GP="false"])
    ])
    ironclad_relaxed_cflags="$KERNEL_CFLAGS"
    TCH_TEST_LINK([KERNEL], [script], [$ironclad_retry_flags])
    ironclad_unrelaxed="${KERNEL_CFLAGS#"$ironclad_relaxed_cflags"}"
    AS_IF([test -n "$ironclad_unrelaxed"], [
        CFLAGS="$CFLAGS$ironclad_unrelaxed"
        ADAFLAGS="$ADAFLAGS$ironclad_unrelaxed"
        ASFLAGS="$ASFLAGS$ironclad_unrelaxed"
    ])
    # The Ada code is compiled with ADAFLAGS, so where they differ from CFLAGS,
    # check the test link with them too.
    AS_IF([test "x$ADAFLAGS" != "x$CFLAGS"], [TCH_TEST_LINK_WITH([KERNEL], [ADAFLAGS])])
])
AC_SUBST([LD_HAS_NO_PIE])
AC_SUBST([LD_HAS_NO_RELAX_GP])
])
