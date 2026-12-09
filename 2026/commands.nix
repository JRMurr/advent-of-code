# Dev commands, run with `dev <command>`. See https://github.com/JRMurr/nargs
{ pkgs, command, ... }:
let
  year = "2026";
  yearRoot = ''"$(${pkgs.git}/bin/git rev-parse --show-toplevel)/${year}"'';
  manifest = ''--manifest-path "${yearRoot}/rust/Cargo.toml"'';
in
{
  run = command "run" {
    description = "run a day, e.g. `dev run --day 01 --part 1 --example`";
  } ''cargo run --release --quiet ${manifest} -- "$@"'';

  get = command "get" { description = "create day from template and download input"; } ''
    rust_root=${yearRoot}/rust
    day=$(printf "%02d" "$((10#''${1:-01}))")
    day_dir="$rust_root/src/days/day$day"

    if [ ! -d "$day_dir" ]; then
      echo "Creating '$day_dir' from template."
      cp -r "$rust_root/day_template" "$day_dir"
    fi

    ${pkgs.aoc-cli}/bin/aoc download -o --day "$day" \
      --input-file "$day_dir/in" \
      --year ${year} \
      --input-only
  '';

  test = command "test" { description = "run tests"; } ''cargo test ${manifest} "$@"'';
}
