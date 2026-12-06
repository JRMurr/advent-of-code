{
  writeShellApplication,
  git,
}:

writeShellApplication {
  name = "run-day";
  runtimeInputs = [ git ];
  text = ''
    YEAR_ROOT="$(git rev-parse --show-toplevel)/2026"

    cargo run --release --quiet --manifest-path "$YEAR_ROOT/rust/Cargo.toml" -- "$@"
  '';
}
