use std::{fs, path::PathBuf};

use clap::{Parser, ValueEnum};

#[allow(dead_code)]
mod utils;

mod days {
    include!(concat!(env!("OUT_DIR"), "/days.rs"));
}

pub struct Day {
    pub part1: fn(&str) -> String,
    pub part2: fn(&str) -> String,
}

#[derive(Clone, Copy, ValueEnum)]
enum Part {
    #[value(name = "1")]
    One,
    #[value(name = "2")]
    Two,
}

#[derive(Parser)]
struct Args {
    /// Day number, e.g. 1 or 01
    #[arg(short, long)]
    day: u8,

    #[arg(short, long)]
    part: Part,

    /// Use in.example instead of in
    #[arg(short, long)]
    example: bool,
}

fn input_path(day: u8, example: bool) -> PathBuf {
    let file = if example { "in.example" } else { "in" };

    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("src/days")
        .join(format!("day{day:02}"))
        .join(file)
}

fn main() {
    let args = Args::parse();

    let Some(day) = days::get(args.day) else {
        eprintln!(
            "Unknown day {}. Run `just get {}` first.",
            args.day, args.day
        );
        std::process::exit(1);
    };

    let path = input_path(args.day, args.example);
    let input = fs::read_to_string(&path)
        .unwrap_or_else(|err| panic!("failed to read {}: {err}", path.display()));

    let solve = match args.part {
        Part::One => day.part1,
        Part::Two => day.part2,
    };
    println!("{}", solve(&input));
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn input_path_pads_day() {
        let path = input_path(3, true);
        assert!(path.ends_with("src/days/day03/in.example"));
    }
}
