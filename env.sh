# Source this file to put the surov3 toolchain on PATH:  source env.sh
# Every location can be overridden by exporting the variable before sourcing.

SUROV_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]:-${(%):-%x}}")" && pwd)"
export SUROV_ROOT

: "${SUROV_TOOLS:=$HOME/tools}"
: "${OSS_CAD_SUITE:=$SUROV_TOOLS/oss-cad-suite}"
: "${RISCV_GCC_HOME:=$(ls -d "$SUROV_TOOLS"/xpack-riscv-none-elf-gcc-* 2>/dev/null | sort -V | tail -1)}"
: "${RISCV_PREFIX:=riscv-none-elf-}"
export SUROV_TOOLS OSS_CAD_SUITE RISCV_GCC_HOME RISCV_PREFIX

# SpinalHDL 1.12 / Scala 2.13.14 / sbt 1.10 are happiest on JDK 21.
if [ -z "$JAVA_HOME" ]; then
  for j in /opt/homebrew/opt/openjdk@21 /usr/local/opt/openjdk@21 /usr/lib/jvm/java-21-openjdk-amd64; do
    if [ -x "$j/bin/java" ]; then export JAVA_HOME="$j"; break; fi
  done
fi
[ -n "$JAVA_HOME" ] && export PATH="$JAVA_HOME/bin:$PATH"

[ -d "$RISCV_GCC_HOME/bin" ] && export PATH="$RISCV_GCC_HOME/bin:$PATH"
# Appended so a system/Homebrew Verilator keeps precedence over the suite's dev build.
[ -d "$OSS_CAD_SUITE/bin" ] && export PATH="$PATH:$OSS_CAD_SUITE/bin"
