# Run every day that has its input, same as `just run`
default: run

# Test everything (`just test`), one year (`just test 2026`) or one day (`just test 2026 1`); `--watch` reruns on change
test *args:
    #!/usr/bin/env bash
    set -euo pipefail
    shopt -s nullglob # drop the glob when a year has no shared files
    set -- {{ args }}
    watch=()
    if [ "${1:-}" = "--watch" ] || [ "${1:-}" = "-w" ]; then watch=(--watch); shift; fi
    sources=(.)
    if [ $# -eq 1 ]; then sources=(project.scala prelude parser "$1"); fi
    if [ $# -ge 2 ]; then
        base="$1/day$(printf '%02d' "$2")"
        sources=(project.scala prelude parser "$base.scala" "$1"/[!d]*.scala)
        if [ -f "$base.test.scala" ]; then sources+=("$base.test.scala"); fi
    fi
    exec scala test --auto-setup-ide=false "${watch[@]}" "${sources[@]}"

# Run everything (`just run`), one year (`just run 2026`) or one day (`just run 2026 1`, input .cache/2026/1.txt); `--watch` reruns one day on change
run *args:
    #!/usr/bin/env bash
    set -euo pipefail
    shopt -s nullglob # drop the glob when a year has no shared files
    set -- {{ args }}
    watch=()
    if [ "${1:-}" = "--watch" ] || [ "${1:-}" = "-w" ]; then watch=(--watch); shift; fi
    if [ $# -ge 2 ]; then
        base="$1/day$(printf '%02d' "$2")"
        sources=(project.scala prelude parser "$base.scala" "$1"/[!d]*.scala)
        exec scala run --auto-setup-ide=false "${watch[@]}" "${sources[@]}" --main-class "$1.day$(printf '%02d' "$2").main"
    fi
    if [ ${#watch[@]} -gt 0 ]; then echo "--watch needs a year and a day" >&2; exit 2; fi
    if [ ! -d "${1:-.}" ]; then echo "no such year: $1" >&2; exit 2; fi
    failed=()
    for file in ${1:-20*}/day??.scala; do
        rg -q '^[^/]*def main' "$file" || continue
        year=${file%%/*}
        day=${file##*/day}
        day=$((10#${day%.scala}))
        # find the input path of a day that opens the file without readInput()
        input=$(rg -o -m1 '\.cache/[0-9]+/[0-9]+\.txt' "$file" || true)
        if rg -q 'readInput\(' "$file"; then input=".cache/$year/$day.txt"; fi
        if [ -n "$input" ] && [ ! -f "$input" ]; then
            echo "== $year $day: skipped, no $input"
            continue
        fi
        echo "== $year $day"
        {{ just_executable() }} run "$year" "$day" || failed+=("$year/$day")
    done
    if [ ${#failed[@]} -gt 0 ]; then echo "failed: ${failed[*]}" >&2; exit 1; fi

# Run the solution or tests in one file (`just file run 2026/day01.scala`); Zed's run buttons call this
file recipe path:
    #!/usr/bin/env bash
    set -euo pipefail
    path="{{ path }}"
    dir=$(dirname "$path")
    day=$(basename "$path")
    if [[ $day != day* ]]; then exec scala test --auto-setup-ide=false project.scala "${path/.test.scala/.scala}" "$path" prelude; fi
    day=${day#day}
    exec just {{ recipe }} "$dir" "$((10#${day%%.*}))"

# Download Scala stdlib sources (for Metals hover docs) and regenerate the BSP config for all files
ide-setup:
    coursier fetch --sources org.scala-lang:scala-library:3.10.1 org.scala-lang:scala3-library_3:3.10.1
    scala-cli setup-ide .
