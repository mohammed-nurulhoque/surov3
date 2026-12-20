#!/usr/bin/env bash
# Run a SpinalHDL main class without sbt startup overhead.
#   scripts/sim.sh [--main=surov3.Surov3CoreSim] [sim options] prog.elf...
# Recompiles (via sbt) when Scala sources are newer than the cached classpath.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

MAIN=surov3.Surov3CoreSim
ARGS=()
for a in "$@"; do
  case "$a" in
    --main=*) MAIN="${a#--main=}" ;;
    *) ARGS+=("$a") ;;
  esac
done

CP_FILE="$ROOT/build/classpath.txt"
mkdir -p "$ROOT/build"
if [ ! -f "$CP_FILE" ] || [ -n "$(find hw/spinal build.sbt -newer "$CP_FILE" -name '*.scala' -o -newer "$CP_FILE" -name 'build.sbt' | head -1)" ]; then
  echo "[sim.sh] compiling..." >&2
  if ! sbt -batch -error "compile" "export Runtime/fullClasspath" > "$CP_FILE.log" 2>&1; then
    cat "$CP_FILE.log" >&2
    exit 1
  fi
  tail -1 "$CP_FILE.log" > "$CP_FILE"
fi

exec java -Xss16m -cp "$(cat "$CP_FILE")" "$MAIN" ${ARGS[@]+"${ARGS[@]}"}
