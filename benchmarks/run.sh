#!/usr/bin/env bash
# Benchmark dotnet-metrics on pinned open-source repositories, and compare
# with the results committed next to this script. Run on demand, not in CI.
#
#   benchmarks/run.sh [--update] [--results FILE] [NAME | NAME=DIR ...]
#
# NAME is one of the pinned corpora below; all five when none is given.
# NAME=DIR analyzes an existing checkout instead of the cached clone: a pinned
# NAME's checkout must be at the pinned commit, and any other NAME is an ad-hoc
# corpus taken at whatever commit it is at. BENCH_<NAME>=DIR (BENCH_ASPNETCORE,
# ...) does the same. Existing checkouts are only read.
#
# Counts that differ from the results file exit 3. --update writes this run's
# results into the file instead. Time, memory and the seconds each analysis
# stage took are reported, never checked.
#
# Environment: BENCH_CACHE (clones and reports, default ~/.cache/dotnet-metrics-bench),
# BENCH_MEMORY_MAX (cgroup cap for each run, default 4G).
set -euo pipefail
# Keep errexit inside $(...), so a failed fetch fails repo[$n]=$(checkout ...).
shopt -s inherit_errexit

declare -A url=(
  [fsharp]=https://github.com/dotnet/fsharp.git
  [aspnetcore]=https://github.com/dotnet/aspnetcore.git
  [efcore]=https://github.com/dotnet/efcore.git
  [virtocommerce]=https://github.com/VirtoCommerce/vc-platform.git
  [nopcommerce]=https://github.com/nopSolutions/nopCommerce.git
)
declare -A pin=(
  [fsharp]=775aac53dbbfbb6f3a3bc7281696d4bf83e4617b
  [aspnetcore]=37c1b59faad79b88391bff53bd2fc0f8a1929941
  [efcore]=c17b95eda51d58a7321af40c6558598fe0a1c43e
  [virtocommerce]=dcf2ec0975c0aa8421baf3766a0269cedc4aabcf
  [nopcommerce]=ccb4dccefa4d469883c9e29e3f595dd3fffb9da3
)
order=(fsharp aspnetcore efcore virtocommerce nopcommerce)

here=$(cd "$(dirname "$0")" && pwd)
root=$(dirname "$here")
results=$here/results.json
cache=${BENCH_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/dotnet-metrics-bench}
cap=${BENCH_MEMORY_MAX:-4G}
update=false
declare -A dir=()
names=()

die() { echo "run.sh: $*" >&2; exit 2; }

while (($#)); do
  case $1 in
    --update) update=true ;;
    --results) shift; (($#)) || die "--results takes a file"; results=$1 ;;
    -h|--help) sed -n '2,17p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *=*) names+=("${1%%=*}"); dir[${1%%=*}]=$(cd "${1#*=}" && pwd) ;;
    -*) die "unknown option $1" ;;
    *) [[ -v pin[$1] ]] || die "$1 isn't pinned; give its checkout as $1=DIR"; names+=("$1") ;;
  esac
  shift
done
((${#names[@]})) || names=("${order[@]}")
for n in "${names[@]}"; do
  var=BENCH_${n^^}
  [[ -v dir[$n] || -z ${!var:-} ]] || dir[$n]=$(cd "${!var}" && pwd)
done

# A shallow clone of the pinned commit, kept in the cache.
fetch() {
  local n=$1 d=$cache/repos/$1
  if [[ $(git -C "$d" rev-parse HEAD 2>/dev/null) != "${pin[$n]}" ]]; then
    echo "== cloning $n at ${pin[$n]:0:12} into $d" >&2
    rm -rf "$d" && mkdir -p "$d"
    git -C "$d" init -q
    git -C "$d" fetch -q --depth 1 "${url[$n]}" "${pin[$n]}"
    git -C "$d" -c advice.detachedHead=false checkout -q FETCH_HEAD
  fi
  echo "$d"
}

checkout() {
  local n=$1
  if [[ -v dir[$n] ]]; then
    local head
    head=$(git -C "${dir[$n]}" rev-parse HEAD 2>/dev/null || echo none)
    if [[ -v pin[$n] && $head != "${pin[$n]}" ]]; then
      die "${dir[$n]} is at $head, not $n's pinned ${pin[$n]}"
    fi
    # --no-optional-locks: don't refresh the index of a checkout we only read.
    if [[ $head != none && -n $(git --no-optional-locks -C "${dir[$n]}" status --porcelain --untracked-files=no) ]]; then
      echo "run.sh: warning: ${dir[$n]} has local changes; counts may differ" >&2
    fi
    echo "${dir[$n]}"
  else
    fetch "$n"
  fi
}

# Another analyzer run at the same time can get both killed for memory.
wait_alone() {
  while pgrep -f '^(\S*/)?(dotnet .*DotnetMetrics|DotnetMetrics)' >/dev/null; do
    echo "== waiting for another dotnet-metrics run to finish" >&2
    sleep 30
  done
}

# Large corpora can exhaust the machine's memory, so every run is capped.
command -v systemd-run >/dev/null ||
  die "systemd-run is needed to cap each run's memory at BENCH_MEMORY_MAX ($cap); none found"
capped=(systemd-run --user --scope -q -p MemoryMax="$cap" -p MemorySwapMax=0)

# The counts that must not change between runs on the same commits.
counts='{
  files: .summary.files,
  files_not_analyzed: .summary.files_not_analyzed,
  functions: .summary.functions,
  sloc: .summary.sloc,
  test_files: .summary.test_files,
  tests: .summary.tests,
  generated: .left_out.generated,
  excluded: .left_out.excluded,
  duplicates: .summary.duplicates,
  clones: .summary.clones,
  clone_families: .summary.clone_families,
  repeated_bodies: .summary.repeated_bodies,
  qualifiers_differ_bodies: .summary.qualifiers_differ_bodies,
  field_renamed_bodies: .summary.field_renamed_bodies,
  parameterized_bodies: .summary.parameterized_bodies,
  property_runs: .summary.property_runs,
  abstractions: .summary.abstractions,
  shared_runs: .summary.shared_runs
}'

declare -A repo=()
for n in "${names[@]}"; do repo[$n]=$(checkout "$n"); done

wait_alone
echo "== building dotnet-metrics" >&2
"${capped[@]}" dotnet build "$root/src/DotnetMetrics" -c Release -v q -nologo >&2
dll=$root/src/DotnetMetrics/bin/Release/net10.0/DotnetMetrics.dll
tool=$(git -C "$root" rev-parse HEAD)
[[ -z $(git -C "$root" status --porcelain -- src) ]] || tool="$tool+dirty"

[[ -f $results ]] || echo '{}' >"$results"

# Reports run to gigabytes, too big to load whole. The counts come from the
# sections at the start, so stream those and stop at the first other one.
leading_sections() {
  jq -cn --stream '
    reduce (label $done | inputs
            | if (.[0][0] | IN("tool", "schema_version", "summary", "left_out")) then . else break $done end
           ) as $e ({}; if ($e | length) == 2 then setpath($e[0]; $e[1]) else . end)' "$1"
}
mkdir -p "$cache/reports"
status=0
for n in "${names[@]}"; do
  commit=$(git -C "${repo[$n]}" rev-parse HEAD 2>/dev/null || echo none)
  report=$cache/reports/$n.json
  timing=$cache/reports/$n.time
  stages=$cache/reports/$n.stages
  wait_alone
  echo "== analyzing $n (${repo[$n]})" >&2
  if ! /usr/bin/time -f '%e %M' -o "$timing" \
       env DOTNET_METRICS_TIMINGS=1 "${capped[@]}" dotnet "$dll" "${repo[$n]}" "$report" --format json --no-git 2>"$stages"; then
    grep -v '^timing ' "$stages" >&2 || true
    echo "run.sh: $n failed: $(tail -1 "$timing")" >&2
    status=1
    continue
  fi
  grep -v '^timing ' "$stages" >&2 || true
  read -r secs kb <"$timing"
  mb=$(((kb + 512) / 1024))
  stage_seconds=$(awk '$1 == "timing" { print $2, $3 }' "$stages" | jq -Rn '[inputs | split(" ") | {key: .[0], value: (.[1] | tonumber)}] | from_entries')
  run=$(leading_sections "$report" |
    jq --arg commit "$commit" --arg tool "$tool" --argjson secs "$secs" --argjson mb "$mb" --argjson stages "$stage_seconds" \
      "{commit: \$commit, tool: \$tool, wall_seconds: \$secs, peak_memory_mb: \$mb, stage_seconds: \$stages, counts: $counts}")

  before=$(jq --arg n "$n" '.[$n] // empty' "$results")
  echo "-- $n at ${commit:0:12}: ${secs}s, ${mb} MB peak"
  if [[ -z $before ]]; then
    echo "   no earlier results"
  else
    jq -rn --argjson a "$before" --argjson b "$run" '
      def pct(x; y): if x == 0 then "" else " (\(((y - x) * 100 / x) | round)%)" end;
      def flat: [paths(scalars) as $p | {key: ($p | map(tostring) | join(".")), value: getpath($p)}] | from_entries;
      (if $a.commit != $b.commit then "   commit: \($a.commit[:12]) -> \($b.commit[:12])" else empty end),
      "   time: \($a.wall_seconds)s -> \($b.wall_seconds)s\(pct($a.wall_seconds; $b.wall_seconds))",
      "   peak memory: \($a.peak_memory_mb) MB -> \($b.peak_memory_mb) MB\(pct($a.peak_memory_mb; $b.peak_memory_mb))",
      ($b.stage_seconds | to_entries[] | .key as $s | ($a.stage_seconds[$s] // null) as $was
       | "   \($s): \(if $was == null then "" else "\($was)s -> " end)\(.value)s\(if $was == null then "" else pct($was; .value) end)"),
      ($a.counts | flat) as $x | ($b.counts | flat) as $y
      | ([$x, $y | keys[]] | unique[]) as $k
      | select($x[$k] != $y[$k])
      | "   \($k): \($x[$k] // "none") -> \($y[$k] // "none")\(if ($x[$k] | type) == "number" and ($y[$k] | type) == "number" then " (\($y[$k] - $x[$k] | if . > 0 then "+\(.)" else tostring end))" else "" end)"'
    if [[ $(jq -c .counts <<<"$before") == $(jq -c .counts <<<"$run") ]]; then
      echo "   counts unchanged"
    elif ! $update; then
      status=$((status ? status : 3))
    fi
  fi
  if $update; then
    jq --arg n "$n" --argjson run "$run" '.[$n] = $run' "$results" >"$results.tmp" && mv "$results.tmp" "$results"
  fi
done
exit $status
