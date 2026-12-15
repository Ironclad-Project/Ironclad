#! /bin/sh
# input-script.sh create|append OUTPUT OBJECT...: write one of gprbuild's
# archives as a linker script that names its objects, so that the final link
# takes them as they are and no archiver is needed. gprbuild passes long lists
# of objects in parts, the first to create and the rest to append.

mode=$1 out=$2
shift 2
if test "$mode" = create; then
    : >"$out" || exit 1
fi
test "$#" -eq 0 || printf 'INPUT("%s")\n' "$@" >>"$out"
