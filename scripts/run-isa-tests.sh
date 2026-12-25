#!/usr/bin/env bash
# Run riscv-tests ISA suites across core configurations.
#   scripts/run-isa-tests.sh                 # RV32 and RV64 matrices
#   XLEN=64 scripts/run-isa-tests.sh         # just one width
#   scripts/run-isa-tests.sh "--issueWidth=2 --dualPort=true --syncRF=false --zba=true"
# Exits non-zero if any configuration fails.
set -uo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/env.sh"
cd "$ROOT"

# Machine tests needing features surov3 does not implement: misaligned-access traps,
# debug triggers, PMP, writable counters, funct7-level illegal-instruction checks.
MI_UNSUPPORTED="ma_addr ma_fetch lw-misaligned sw-misaligned ld-misaligned sd-misaligned breakpoint pmpaddr instret_overflow shamt"

if [ $# -gt 0 ]; then
  CONFIGS=("$@")
else
  RV32=()
  for w in 1 2 4; do
    for dp in false true; do
      [ "$w" = 4 ] && [ "$dp" = false ] && continue
      for sync in false true; do
        for zba in false true; do
          [ "$w" != 1 ] && [ "$zba" = false ] && continue
          RV32+=("--issueWidth=$w --dualPort=$dp --syncRF=$sync --zba=$zba")
        done
      done
    done
  done
  for sync in false true; do
    RV32+=("--issueWidth=1 --regCount=16 --dualPort=false --syncRF=$sync --zba=true")
  done
  for sync in false true; do
    RV32+=("--issueWidth=1 --dualPort=false --syncRF=$sync --zba=false --traps=true")
  done
  RV64=()
  for sync in false true; do
    for regs in 32 16; do
      RV64+=("--xlen=64 --regCount=$regs --syncRF=$sync")
      RV64+=("--xlen=64 --regCount=$regs --syncRF=$sync --dualPort=true --zba=true")
    done
    RV64+=("--xlen=64 --syncRF=$sync --traps=true")
  done
  for regs in 32 16; do
    RV64+=("--xlen=64 --regCount=$regs --traps=true --resetVector=0x8000000000001000")
  done
  for w in 2 4; do
    RV64+=("--xlen=64 --issueWidth=$w --dualPort=true --zba=true")
  done
  # Preserve the extension-off matrix. Exercise both RF timings, the small E
  # core, the dual-port ALU, multi-issue hazards and the trap decoder with it on.
  RV32=("${RV32[@]/%/ --zmmul=false}")
  RV64=("${RV64[@]/%/ --zmmul=false}")
  for cfg in "--regCount=16" "--regCount=16 --syncRF=false --x0Guard=true" \
             "--dualPort=true --zba=true" "--issueWidth=2 --syncRF=false" \
             "--issueWidth=4 --dualPort=true --zba=true" "--traps=true"; do
    RV32+=("$cfg")
    RV64+=("--xlen=64 $cfg")
  done
  # Exercise the barrel without feedback, and shNadd's retained r1 path with
  # both RF timings, including the two-read-port and multi-issue cases.
  for cfg in "--regCount=16" "--syncRF=false --zba=true" \
             "--issueWidth=2 --dualPort=true --zba=true --zmmul=false" \
             "--traps=true"; do
    RV32+=("--barrelShifter=true $cfg")
    RV64+=("--xlen=64 --barrelShifter=true $cfg")
  done
  # Single-port rd -> rs1 forwarding with both RF timings and shifters.
  for cfg in "--regCount=16 --x0Guard=true --zba=true" \
             "--regCount=16 --syncRF=false --barrelShifter=true" \
             "--syncRF=false --zba=true --zmmul=false" "--traps=true"; do
    RV32+=("--forward=true $cfg")
    RV64+=("--xlen=64 --forward=true $cfg")
  done
  # Same-group bypass and multiplier arbitration. The unshared, non-forwarded
  # two-wide case is already in the Zmmul matrix above.
  for cfg in "--regCount=16 --forward=true --barrelShifter=true --x0Guard=true" \
             "--sharedMul=true --zba=true" \
             "--regCount=16 --forward=true --sharedMul=true --barrelShifter=true --x0Guard=true" \
             "--syncRF=false --forward=true --sharedMul=true --zba=true" \
             "--dualPort=true --sharedMul=true" \
             "--syncRF=false --forward=true --zmmul=false"; do
    RV32+=("--issueWidth=2 $cfg")
    RV64+=("--xlen=64 --issueWidth=2 $cfg")
  done
  # Previous-group results into either rs1, independent of same-group RAW.
  for cfg in "--regCount=16 --barrelShifter=true --x0Guard=true" \
             "--regCount=16 --forward=true --barrelShifter=true --x0Guard=true" \
             "--syncRF=false --sharedMul=true --zba=true" \
             "--regCount=16 --forward=true --sharedMul=true --barrelShifter=true --x0Guard=true" \
             "--syncRF=false --forward=true --sharedMul=true --zba=true" \
             "--zmmul=false --zba=true"; do
    RV32+=("--issueWidth=2 --groupForward=true $cfg")
    RV64+=("--xlen=64 --issueWidth=2 --groupForward=true $cfg")
  done
  case "${XLEN:-both}" in
    32) CONFIGS=("${RV32[@]}") ;;
    64) CONFIGS=("${RV64[@]}") ;;
    both) CONFIGS=("${RV32[@]}" "${RV64[@]}") ;;
    *) echo 'XLEN must be 32 or 64' >&2; exit 1 ;;
  esac
fi

LOGDIR="$ROOT/build/isa-logs"
mkdir -p "$LOGDIR"
overall=0
built=""
printf "%-28s %6s %6s\n" "config" "pass" "fail"
for cfg in "${CONFIGS[@]}"; do
  isa=rv32
  [[ "$cfg" == *"--xlen=64"* ]] && isa=rv64
  if [[ "$built" != *"$isa"* ]]; then
    make -s -C sw XLEN="${isa#rv}" isa isa-e isa-p >/dev/null || exit 1
    built+=" $isa"
  fi
  dir=build/sw/isa
  [[ "$cfg" == *"--regCount=16"* ]] && dir=build/sw/isa-e
  # With traps, ECALL enters the handler, so use the stock riscv-tests env (tohost exit).
  [[ "$cfg" == *"--traps=true"* ]] && dir=build/sw/isa-p
  tests=("$dir"/"${isa}"ui-*.elf)
  [[ "$cfg" == *"--zba=true"* ]] && tests+=("$dir"/"${isa}"uzba-*.elf)
  if [[ "$cfg" != *"--zmmul=false"* ]]; then
    tests+=("$dir"/"${isa}"um-mul*.elf)
    if [[ "$cfg" == *"--traps=true"* ]]; then
      tests+=("$dir/$isa-zmmul-illegal.elf")
    else
      tests+=("build/sw/isa-e/$isa-mul-check.elf")
    fi
  fi
  if [[ "$isa" == rv64 && "$cfg" == *"--traps=true"* && "$cfg" == *"--resetVector=0x8000000000001000"* ]]; then
    base=rv64i
    [[ "$cfg" == *"--regCount=16"* ]] && base=rv64e
    tests=("$dir/$base-machine.elf")
  elif [[ "$cfg" == *"--traps=true"* ]]; then
    if [[ "$cfg" == *"--regCount=16"* ]]; then
      echo "env/p requires 32 registers; use the RV64E high-vector machine test" >&2
      exit 1
    fi
    for t in "$dir"/"${isa}"mi-*.elf; do
      n=$(basename "$t" .elf); n=${n#${isa}mi-}
      [[ " $MI_UNSUPPORTED " == *" $n "* ]] || tests+=("$t")
    done
  elif [[ "$cfg" == *"--issueWidth=2"* || "$cfg" == *"--issueWidth=4"* ]]; then
    tests+=("build/sw/isa/$isa-fence-group.elf")
    if [[ "$cfg" == *"--issueWidth=2"* && "$cfg" != *"--dualPort=true"* &&
          "$cfg" != *"--zmmul=false"* && "$cfg" != *"--counters=false"* ]]; then
      pair=private
      [[ "$cfg" == *"--sharedMul=true"* ]] && pair=shared
      [[ "$cfg" == *"--forward=true"* ]] && pair+="-fwd"
      tests+=("build/sw/isa-e/$isa-pair-$pair.elf")
    fi
    if [[ "$cfg" == *"--groupForward=true"* && "$cfg" != *"--counters=false"* ]]; then
      tests+=("build/sw/isa-e/$isa-group-forward.elf")
    fi
  elif [[ "$cfg" == *"--forward=true"* && "$cfg" != *"--counters=false"* ]]; then
    tests+=("build/sw/isa-e/$isa-forward.elf")
  fi
  name=$(echo "$cfg" | tr -d ' -' | tr '=' '_')
  log="$LOGDIR/$name.log"
  # shellcheck disable=SC2086
  scripts/sim.sh $cfg "${tests[@]}" > "$log" 2>&1
  rc=$?
  pass=$(grep -c "^RESULT PASS" "$log")
  fail=$(grep -c "^RESULT FAIL" "$log")
  if [ "$rc" -ne 0 ] && [ "$fail" -eq 0 ] || [ "$((pass + fail))" -ne "${#tests[@]}" ]; then
    echo "    incomplete run: see $log" >&2
    fail=$((fail + 1))
  fi
  printf "%-28s %6s %6s\n" "$(grep -m1 '^Config:' "$log" | awk '{print $2}')" "$pass" "$fail"
  if [ "$fail" -ne 0 ]; then
    overall=1
    grep "^RESULT FAIL" "$log" | sed 's/^/    /'
  fi
done
exit $overall
