# GNAT_DIR
# Sets CC_DIR to the directory of CC where a GNAT lives there, or else to
# nothing.
AC_DEFUN([GNAT_DIR], [
# gprconfig searches PATH for the toolchain, which may not be the one CC points
# to, and the driver would then come from CC and the runtime from elsewhere.
# Point it at CC's directory when a GNAT lives there, else leave it to PATH, as
# is the case for compiler caches and other things that are not toolchains.
cc_cmd="$(printf '%s\n' "$CC" | cut -f 1 -d " ")"
cc_dir="$(dirname "$(command -v "$cc_cmd")")"
CC_DIR=""
for cc_gnatls in "$cc_dir"/*gnatls; do
    AS_IF([test -f "$cc_gnatls" && test -x "$cc_gnatls"],
        [CC_DIR="$cc_dir"])
done
AC_MSG_CHECKING([for a GNAT installation next to $cc_cmd])
AC_MSG_RESULT([${CC_DIR:-no, leaving the search to PATH}])
AC_SUBST([CC_DIR])
])
