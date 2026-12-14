#  configure.ac: Configure template of the project.
#  Copyright (C) 2025 streaksu
#
#  This program is free software: you can redistribute it and/or modify
#  it under the terms of the GNU General Public License as published by
#  the Free Software Foundation, either version 3 of the License, or
#  (at your option) any later version.
#
#  This program is distributed in the hope that it will be useful,
#  but WITHOUT ANY WARRANTY; without even the implied warranty of
#  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#  GNU General Public License for more details.
#
#  You should have received a copy of the GNU General Public License
#  along with this program.  If not, see <http://www.gnu.org/licenses/>.

# Project initialization.
AC_PREREQ([2.63])
AC_INIT([Ironclad], [m4_esyscmd([./version.sh])], [https://ironclad-os.org/contributing.html], [ironclad], [https://ironclad-os.org/])
###############################################################################
# General project options.
AC_CONFIG_AUX_DIR([build-aux])
AC_CONFIG_MACRO_DIRS([m4 autoconf-toolchain-helper])

SRCDIR="$(cd "$srcdir" && pwd -P)"
AC_SUBST([SRCDIR])

# The build directory ends up in debug information just like the source one,
# and is mapped away in the project files, to keep builds path independent.
BUILDDIR="$(pwd -P)"
AC_SUBST([BUILDDIR])

# The source path is re-evaluated by config.status and names make
# prerequisites, while the build path reaches the project files' string
# literals and gprconfig's comma separated command line. '&' otherwise yields
# an empty GNUmakefile with configure still exiting 0. The assembler splits a
# prefix map at its first '=', so either path containing one stays in the
# debug information. The source path also names the linker script through
# -Wl, which splits it at commas. gprbuild rejects a tab or a newline inside a
# project file's string literal.
AC_MSG_CHECKING([whether the source and build directory paths are usable])
TCH_PATH_CHARACTER([the source directory path], ["$SRCDIR"],
    ['"' "'" ':' '`' '#' '$' '&' ';' '|' ',' '=' tab newline], [move the source tree])
TCH_PATH_CHARACTER([the build directory path], ["$BUILDDIR"],
    ['"' "'" ':' '&' ',' '=' tab newline], [use a different build directory])
AC_MSG_RESULT([yes])

AC_CANONICAL_HOST
case "$host_cpu" in
    amd64) host_cpu=x86_64 ;;
esac

###############################################################################
# Platform acquisition and checking.
AC_ARG_VAR([PLATFORM], [target platform to build Ironclad for @<:@default: limine@:>@])
: "${PLATFORM:=limine}"

AC_MSG_CHECKING([whether $PLATFORM is a valid target platform])
AS_CASE([$PLATFORM],
    [limine], [AC_MSG_RESULT([yes])],
    [AC_MSG_RESULT([no])
     AC_MSG_ERROR([$PLATFORM is not a valid target platform])])

# Check if the platform supports the architecture, as the build would
# otherwise only fail once it is under way.
AC_MSG_CHECKING([whether the $PLATFORM platform supports $host_cpu])
AS_CASE([$host_cpu-$PLATFORM],
    [riscv64-limine|x86_64-limine], [AC_MSG_RESULT([yes])],
    [AC_MSG_RESULT([no])
     AC_MSG_ERROR([$host_cpu is not a supported architecture for the $PLATFORM platform])])

TCH_REL2ABS

werror_state="no"
AC_ARG_ENABLE([werror],
    [AS_HELP_STRING([--enable-werror], [treat warnings as errors])],
    [werror_state="$enableval"])
AS_IF([test "x$werror_state" = "xyes"],
    [WERROR_FLAG="-Werror"],
    [WERROR_FLAG="-Wno-error"])
AC_SUBST([WERROR_FLAG])

AC_PROG_MKDIR_P
MKDIR_P="$(tch_rel2abs "$MKDIR_P")"
AC_PROG_INSTALL
INSTALL="$(tch_rel2abs "$INSTALL")"
AC_PROG_GREP
GREP="$(tch_rel2abs "$GREP")"
AC_PROG_SED
SED="$(tch_rel2abs "$SED")"
AC_PROG_AWK
AWK="$(tch_rel2abs "$AWK")"

AC_CHECK_PROG([FIND_FOUND], [find], [yes])
AS_IF([test "x$FIND_FOUND" != "xyes"],
    [AC_MSG_ERROR([find not found, please install find before configuring])])

TCH_PROG_GNU_MAKE([3.81])

AC_ARG_VAR([AR], [archiver command])
TCH_GET_PROG([AR], [gcc-ar], [tool])
AC_ARG_VAR([CC], [C compiler command])
TCH_GET_PROG([CC], [gcc], [tool])

GNAT_DIR
AC_ARG_VAR([STRIP], [strip command])
TCH_GET_PROG([STRIP], [strip], [tool])

m4_define([DEFAULT_CFLAGS], [-g -O2 -pipe])
AC_ARG_VAR([CFLAGS], [C compiler flags @<:@default: ]DEFAULT_CFLAGS[@:>@])
: "${CFLAGS=DEFAULT_CFLAGS}"

AC_ARG_VAR([ADAFLAGS], [Ada flags @<:@default: same as CFLAGS@:>@])
: "${ADAFLAGS=$CFLAGS}"

AC_ARG_VAR([ASFLAGS], [assembler flags @<:@default: same as CFLAGS@:>@])
: "${ASFLAGS=$CFLAGS}"

m4_define([DEFAULT_CPPFLAGS], [])
AC_ARG_VAR([CPPFLAGS], [C preprocessor flags @<:@default: ]DEFAULT_CPPFLAGS[@:>@])
: "${CPPFLAGS=DEFAULT_CPPFLAGS}"

m4_define([DEFAULT_LDFLAGS], [])
AC_ARG_VAR([LDFLAGS], [linker flags @<:@default: ]DEFAULT_LDFLAGS[@:>@])
: "${LDFLAGS=DEFAULT_LDFLAGS}"

IRONCLAD_TOOLCHAIN
###############################################################################
# A ton of tools use source date epoch in order to not use date in the effort
# of doing reproducible builds.
# This command uses git, but thats no biggie because there is a fallback if
# no git is present and it is meant to only be run when regenerating, so
# tarball users will (ideally) never see this.
SOURCE_DATE_EPOCH="m4_esyscmd([if git log -1 >/dev/null 2>&1; then git -c log.showSignature=false log -1 --pretty=%ct | tr -d '\n'; else printf 1546300800; fi])"
AC_SUBST([SOURCE_DATE_EPOCH])
# The same instant in the form touch(1) takes, for the release tarball.
SOURCE_DATE_EPOCH_TOUCH="m4_esyscmd([if git log -1 >/dev/null 2>&1; then TZ=UTC0 git -c log.showSignature=false log -1 --pretty=%cd --date='format-local:%Y%m%d%H%M' | tr -d '\n'; else printf 201901010000; fi])"
AC_SUBST([SOURCE_DATE_EPOCH_TOUCH])
###############################################################################
# Get programs and put them in comfortable variables.

AC_ARG_VAR([MAKEINFO], [makeinfo command])
TCH_GET_PROG([MAKEINFO], [makeinfo])
AC_ARG_VAR([TEXI2DVI], [texi2dvi command])
TCH_GET_PROG([TEXI2DVI], [texi2dvi], [], [no-err])
AC_ARG_VAR([TEXI2HTML], [texi2html command])
TCH_GET_PROG([TEXI2HTML], [makeinfo --no-split --html], [], [no-err])
AC_ARG_VAR([GPRBUILD], [gprbuild command])
TCH_GET_PROG([GPRBUILD], [gprbuild])

# gprbuild does not detect compilers itself, it runs gprconfig, which several
# distributions package separately. It is looked for next to gprbuild first and
# in PATH second, so check both, else the build dies halfway through with a
# cryptic 'could not locate gprconfig for auto-configuration'.
AC_ARG_VAR([GPRCONFIG], [gprconfig command])
AS_IF([test "x${GPRCONFIG+set}" != "xset"], [
    gprbuild_cmd="$(printf '%s\n' "$GPRBUILD" | cut -f 1 -d " ")"
    gprconfig_path="$(dirname "$(command -v "$gprbuild_cmd")")/gprconfig"
    AS_IF([test -f "$gprconfig_path" && test -x "$gprconfig_path"],
        [GPRCONFIG="$gprconfig_path"])
])
TCH_GET_PROG([GPRCONFIG], [gprconfig])
AC_ARG_VAR([GNATPROVE], [gnatprove command])
TCH_GET_PROG([GNATPROVE], [gnatprove], [], [no-err])

GET_TOOL_FROM_GPRBUILD([GPRBIND], [gprbind])
GET_TOOL_FROM_GPRBUILD([GPRLIB], [gprlib])
###############################################################################
# Finalize the settings and output the files.
AC_PREFIX_DEFAULT([/usr/local])
AC_CONFIG_FILES([GNUmakefile ironclad.gpr rts.gpr gprconfig/compilers.xml gprconfig/gprconfig.xml])
AC_OUTPUT
