#!/usr/bin/env bash
# Equivalence check (Yosys equiv_*): the --rvfi=true build, with the rvfi_* outputs removed,
# against the normal build of the same configuration.
#   scripts/formal/rvfi-equiv.sh [generator options]     (default: --syncRF=false)
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

OPTS=${*:---syncRF=false}
OUT=build/formal/equiv
rm -rf "$OUT"
mkdir -p "$OUT"
# shellcheck disable=SC2086
scripts/sim.sh --main=surov3.Surov3CoreVerilog $OPTS --x0Guard=true --out="$OUT/gold" > "$OUT/gold.log"
# shellcheck disable=SC2086
scripts/sim.sh --main=surov3.Surov3CoreVerilog $OPTS --x0Guard=true --rvfi=true --out="$OUT/gate" > "$OUT/gate.log"
cp "$OUT/gold/Surov3_RF_Top.v" "$OUT/gold.v"
cp "$OUT/gate/Surov3_RF_Top.v" "$OUT/gate.v"
cp formal/rvfi_equiv.ys "$OUT/"
cd "$OUT"
yosys -q -l equiv.log rvfi_equiv.ys > /dev/null 2>&1 && result=PASS || result=FAIL
grep -E "Found [0-9]+ \$equiv cells|Of those cells [0-9]+ are proven|unproven" equiv.log | tail -3
echo "rvfi equivalence ($OPTS): $result"
[ "$result" = PASS ]
