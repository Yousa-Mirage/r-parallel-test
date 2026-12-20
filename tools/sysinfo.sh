#!/usr/bin/env bash
#
# Print a snapshot of the machine configuration that matters for parallel
# benchmarks: CPU, NUMA, frequency scaling, memory, shared memory,
# filesystems, limits, cgroup/affinity, Slurm, and current load.
#
#   tools/sysinfo.sh > system.txt
#
# Every command is optional: missing tools or files are reported, not fatal.

section() { printf '\n## %s\n\n' "$1"; }
run() {
  printf '$ %s\n' "$*"
  "$@" 2>&1 || printf '(not available: exit %s)\n' "$?"
  echo
}
show_file() {
  for f in "$@"; do
    if [ -r "$f" ]; then printf '%s: %s\n' "$f" "$(tr '\n' ' ' < "$f")"; else printf '%s: (not available)\n' "$f"; fi
  done
  echo
}

section "Host"
run hostname
run date -Is
run uname -a
run cat /etc/os-release
run ldd --version

section "CPU"
run lscpu

section "NUMA"
if command -v numactl > /dev/null; then
  run numactl --hardware
else
  for n in /sys/devices/system/node/node[0-9]*; do
    [ -d "$n" ] && show_file "$n/cpulist" && grep MemTotal "$n/meminfo"
  done
fi

section "CPU frequency and SMT"
show_file /sys/devices/system/cpu/cpu0/cpufreq/scaling_driver \
  /sys/devices/system/cpu/cpu0/cpufreq/scaling_governor \
  /sys/devices/system/cpu/cpu0/cpufreq/cpuinfo_min_freq \
  /sys/devices/system/cpu/cpu0/cpufreq/cpuinfo_max_freq \
  /sys/devices/system/cpu/intel_pstate/no_turbo \
  /sys/devices/system/cpu/cpufreq/boost \
  /sys/devices/system/cpu/smt/control \
  /sys/devices/system/cpu/smt/active

section "Memory"
run free -g
run grep -E 'MemTotal|MemAvailable|SwapTotal|HugePages_Total|Hugepagesize' /proc/meminfo
show_file /sys/kernel/mm/transparent_hugepage/enabled \
  /sys/kernel/mm/transparent_hugepage/defrag \
  /proc/sys/vm/overcommit_memory /proc/sys/vm/swappiness

section "Shared memory (mori, mizu)"
run df -h /dev/shm
show_file /proc/sys/kernel/shmmax /proc/sys/kernel/shmall

section "Filesystems"
run df -hT "$HOME" /tmp "${TMPDIR:-/tmp}"
run findmnt -T "$HOME"

section "Limits"
run bash -c 'ulimit -a'
show_file /proc/sys/kernel/pid_max /proc/sys/kernel/threads-max /proc/sys/fs/file-max

section "cgroup and CPU affinity of this process"
run grep -E 'Cpus_allowed_list|Mems_allowed_list' /proc/self/status
run nproc
run cat /proc/self/cgroup
cg=$(awk -F: '$1 == "0" {print $3}' /proc/self/cgroup 2>/dev/null)
if [ -n "$cg" ] && [ -d "/sys/fs/cgroup$cg" ]; then
  show_file "/sys/fs/cgroup$cg/cpuset.cpus.effective" "/sys/fs/cgroup$cg/memory.max" \
    "/sys/fs/cgroup$cg/cpu.max"
fi

section "Slurm"
# Resource-related variables only: no user, account, or job ids.
run bash -c "env | grep -E '^SLURM_(CPUS_ON_NODE|CPUS_PER_TASK|HINT|JOB_CPUS_PER_NODE|JOB_NUM_NODES|JOB_PARTITION|MEM_PER_NODE|NNODES|NTASKS|NPROCS|TASKS_PER_NODE)=' | sort"
if command -v scontrol > /dev/null; then
  run bash -c "scontrol show config | grep -E 'SLURM_VERSION|SelectType|TaskPlugin|TaskAffinity|ProctrackType|JobAcctGatherType|CgroupPlugin'"
fi

section "Load and other activity"
run uptime
run bash -c 'top -bn1 -o %CPU | head -20'
