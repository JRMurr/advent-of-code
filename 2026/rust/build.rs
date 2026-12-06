//! Generates the day registry from every `src/days/dayNN/mod.rs`.

use std::{env, fs, path::Path};

const DAYS_DIR: &str = "src/days";

fn main() {
    println!("cargo:rerun-if-changed={DAYS_DIR}");

    let manifest_dir = env::var("CARGO_MANIFEST_DIR").unwrap();
    let days_dir = Path::new(&manifest_dir).join(DAYS_DIR);

    let mut days: Vec<(u8, String)> = fs::read_dir(&days_dir)
        .unwrap()
        .filter_map(|entry| {
            let path = entry.ok()?.path();
            let name = path.file_name()?.to_str()?.to_string();
            let num = name.strip_prefix("day")?.parse().ok()?;
            path.join("mod.rs").is_file().then_some((num, name))
        })
        .collect();
    days.sort();

    let mut out = String::new();
    for (_, name) in &days {
        let mod_path = days_dir.join(name).join("mod.rs");
        out += &format!("#[path = {:?}]\npub mod {name};\n", mod_path.display().to_string());
    }

    out += "\npub fn get(day: u8) -> Option<crate::Day> {\n    match day {\n";
    for (num, name) in &days {
        out += &format!(
            "        {num} => Some(crate::Day {{\n            \
             part1: |input| {name}::part1(input).to_string(),\n            \
             part2: |input| {name}::part2(input).to_string(),\n        \
             }}),\n"
        );
    }
    out += "        _ => None,\n    }\n}\n";

    let out_path = Path::new(&env::var("OUT_DIR").unwrap()).join("days.rs");
    fs::write(out_path, out).unwrap();
}
