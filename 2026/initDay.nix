{
  writeShellApplication,
  git,
  aoc-cli,
}:

writeShellApplication {
  name = "init-day";
  runtimeInputs = [
    git
    aoc-cli
  ];
  text = ''
    if [ -z "''${1:-}" ]; then
      echo "Usage: $0 <day>"
      exit 1
    fi

    RUST_ROOT="$(git rev-parse --show-toplevel)/2026/rust"
    day=$(printf "%02d" "$((10#$1))")
    day_dir="$RUST_ROOT/src/days/day$day"

    if [ ! -d "$day_dir" ]; then
      echo "Creating '$day_dir' from template."
      cp -r "$RUST_ROOT/day_template" "$day_dir"
    fi

    aoc download -o --day "$day" \
        --input-file "$day_dir/in" \
        --year 2026 \
        --input-only
  '';
}
