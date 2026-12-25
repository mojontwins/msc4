#!/bin/sh
# compare.sh - Do two builds of msc4 compile the same?
#
#	tests/compare.sh OLD_MSC4 NEW_MSC4 [SCRIPT.spt ...]
#
# Compiles tests/all/all.spt and the scripts given in every mode, with each of
# the two, and compares everything they write (but the version, in the log).
# Lists the runs that worked with OLD and are not the same with NEW: no engine's
# output should change unless that is what the change is for. Also checks that
# targets/gb.bi is the one targets/gb.tpl makes (if fbc is there).

[ $# -ge 2 ] || { sed -n '2,12s/^# \{0,1\}//p' "$0"; exit 1; }
OLD=$(realpath "$1"); NEW=$(realpath "$2"); shift 2
HERE=$(cd "$(dirname "$0")" && pwd)
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

# $1: msc4, $2: script, $3: folder, the rest: arguments
run () {
	m=$1; s=$2; d=$3; shift 3
	mkdir -p "$d"; cp "$s" "$d/script.spt"
	(cd "$d" && timeout 20 "$m" in=script.spt "$@" 2>&1 | tail -n +2 > log.txt)
	# (the interpreter is what is written last, and only if all went well)
	grep -q '^DONE!\|^Wrote.*msc' "$d/log.txt" && ! grep -q ERROR "$d/log.txt"
}

n=0; bad=0
for s in "$HERE/all/all.spt" "$@"; do
	s=$(realpath "$s")
	while read -r args; do
		[ -n "$args" ] || continue
		n=$((n + 1))
		run "$OLD" "$s" "$T/a" $args; worked=$?
		run "$NEW" "$s" "$T/b" $args
		if [ $worked = 0 ] && ! diff -r "$T/a" "$T/b" > /dev/null; then
			bad=$((bad + 1))
			echo "DIFFERENT: $s  $args"
			diff -rq "$T/a" "$T/b" | sed "s#$T/##g; s/^/    /"
		fi
		rm -rf "$T/a" "$T/b"
	done <<-MODES
		v=3 target=zx rooms=60
		v=3 target=cpc rooms=60 jumptable
		v=3 target=zx rooms=60 noindexed fastnpant
		v=3 target=zx rooms=60 banked
		v=3 target=gb rooms=60
		v=3 target=gb rooms=60 jumptable
		v=3 target=c64 rooms=60
		v=3 target=c64 rooms=60 jumptable
		v=3 target=zx81
		v=3_100 output=c rooms=60
		v=3_100 output=c rooms=60 textwidth=18
		v=3_100 output=c rooms=60 textres
		v=3.1 target=zx rooms=60
		v=4.X target=zx rooms=60
		v=4.X target=cpc rooms=60
		v=4.5 target=zx rooms=60
		v=4.6 target=zx rooms=60 texts=texts.h
		v=mk2v1 target=zx rooms=60 texts=texts.h
		v=mk2v1 target=zx rooms=60 texts=texts.h rampage
		v=5.X rooms=60
	MODES
done
echo "$n runs, $bad different"

if command -v fbc > /dev/null; then
	fbc -x "$T/tpl2bi" "$HERE/../tools/tpl2bi.bas" &&
	"$T/tpl2bi" "$HERE/../targets/gb.tpl" "$T/gb.bi" gb > /dev/null &&
	if cmp -s "$T/gb.bi" "$HERE/../targets/gb.bi"; then echo "targets/gb.bi is up to date"
	else echo "targets/gb.bi is NOT the one targets/gb.tpl makes: run tools/tpl2bi"; bad=1; fi
fi
[ $bad = 0 ]
