# Run one day's tests (`just test 2026 1`), or every test with no arguments; `--watch` reruns on change
test *args:
    #!/usr/bin/env bash
    set -euo pipefail
    set -- {{ args }}
    watch=()
    if [ "${1:-}" = "--watch" ] || [ "${1:-}" = "-w" ]; then watch=(--watch); shift; fi
    if [ $# -eq 0 ]; then
        exec scala test --auto-setup-ide=false "${watch[@]}" .
    fi
    base="$1/day$(printf '%02d' "$2")"
    tests=()
    if [ -f "$base.test.scala" ]; then tests+=("$base.test.scala"); fi
    exec scala test --auto-setup-ide=false "${watch[@]}" project.scala "$base.scala" "${tests[@]}" prelude

# Run one day's solution with its input (`just run 2026 1` reads .cache/2026/1.txt); `--watch` reruns on change
run *args:
    #!/usr/bin/env bash
    set -euo pipefail
    set -- {{ args }}
    watch=()
    if [ "${1:-}" = "--watch" ] || [ "${1:-}" = "-w" ]; then watch=(--watch); shift; fi
    year=$1
    base="$year/day$(printf '%02d' "$2")"
    exec scala run --auto-setup-ide=false "${watch[@]}" project.scala "$base.scala" prelude --main-class "$year.day$(printf '%02d' "$2").main"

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
