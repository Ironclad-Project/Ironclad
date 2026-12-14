# GET_TOOL_FROM_GPRBUILD(UPPERCASEVAR, default program)
# Resolves VAR to the path of a program that gprbuild runs from its own
# directories, honouring a user-supplied value if there is one.
AC_DEFUN([GET_TOOL_FROM_GPRBUILD], [
    AC_ARG_VAR([$1], [$2 executable path])

    AC_MSG_CHECKING([for $2])
    gprbuild_path="$(command -v "$(printf '%s\n' "$GPRBUILD" | cut -f 1 -d " ")")"

    if test "x$$1" = "x"; then
        $1="$(dirname "$gprbuild_path")"/../libexec/gprbuild/$2
        if ! ( test -f "$$1" && test -x "$$1"); then
            $1="$(dirname "$gprbuild_path")"/../lib/gprbuild/$2
        fi
        if ! ( test -f "$$1" && test -x "$$1"); then
            AC_MSG_RESULT([no])
            AC_MSG_ERROR([No recorded path to $2 valid])
        fi
    else
        if ! ( test -f "$$1" && test -x "$$1"); then
            AC_MSG_RESULT([no])
            AC_MSG_ERROR([Provided $2 path not valid])
        fi
    fi
    AC_MSG_RESULT([$$1])
])
