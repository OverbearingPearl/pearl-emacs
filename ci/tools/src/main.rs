//! Command-line entry for `ci-tools`, the parsing half of the ci-rust suite.
//!
//! The shell orchestrator (`run-checks.sh`) owns discovery, the check table and
//! the gate; this binary owns everything that needs to read Rust or TOML: the
//! merged configuration, file classification, and the structural checks. Each
//! `check <name>` subcommand prints findings as tab-separated records on stdout
//! and exits zero; the orchestrator decides what fails.

mod checks;
mod config;
mod files;
mod findings;
mod size;

use anyhow::{Context, Result, bail};
use std::path::PathBuf;

fn main() {
    if let Err(err) = run() {
        eprintln!("ci-tools: {err:#}");
        std::process::exit(2);
    }
}

fn run() -> Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let Some(cmd) = args.first() else {
        bail!("usage: ci-tools <config|files|explain|check|size> ...");
    };
    // Every subcommand takes `--root DIR` (the project) and `--suite DIR` (the
    // ci/ checkout). They default to the working directory and its `ci/`.
    let root = flag(&args, "--root").unwrap_or_else(|| ".".into());
    let suite = flag(&args, "--suite").unwrap_or_else(|| "ci".into());
    let root = PathBuf::from(root);
    let suite = PathBuf::from(suite);
    let cfg = config::Config::load(&root, &suite).context("loading configuration")?;

    // `--root` and `--suite` are consumed above, from wherever they appear.
    // Drop them from what the subcommand sees: a subcommand reads its own
    // positional arguments from the front of the list (`config get <key>`), so
    // leaving a global flag in there made the key the literal `--root` when a
    // caller wrote the flags first.
    let tail = without_global_flags(&args[1..]);
    match cmd.as_str() {
        "config" => config::cli(&cfg, &tail),
        "files" => files::cli(&cfg, &root, &tail),
        "explain" => files::explain(&cfg, &root, &tail),
        "size" => size::cli(&cfg, &root, &tail),
        "check" => {
            let Some(name) = tail.first() else {
                bail!("usage: ci-tools check <name> [--root DIR] [--suite DIR]");
            };
            let rest: Vec<String> = tail[1..].to_vec();
            checks::dispatch(name, &cfg, &root, &suite, &rest)
        }
        other => bail!("unknown subcommand: {other}"),
    }
}

/// The arguments with every `--root DIR` / `--suite DIR` pair removed.
fn without_global_flags(args: &[String]) -> Vec<String> {
    let mut out = Vec::new();
    let mut i = 0;
    while i < args.len() {
        if args[i] == "--root" || args[i] == "--suite" {
            i += 2;
            continue;
        }
        out.push(args[i].clone());
        i += 1;
    }
    out
}

/// Read `--name VALUE` from an argument list.
pub fn flag(args: &[String], name: &str) -> Option<String> {
    args.iter()
        .position(|a| a == name)
        .and_then(|i| args.get(i + 1))
        .cloned()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn args(list: &[&str]) -> Vec<String> {
        list.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn global_flags_are_dropped_wherever_they_stand() {
        assert_eq!(
            without_global_flags(&args(&["get", "--root", ".", "--suite", "ci", "perf.x"])),
            vec!["get", "perf.x"]
        );
        assert_eq!(
            without_global_flags(&args(&["get", "perf.x", "--root", ".", "--suite", "ci"])),
            vec!["get", "perf.x"]
        );
    }
}
