//! Prints the directives and attributes of the `.df` files it gets, and the
//! attributes that the model does not read (`docs/design/schema-tree.md`).
//!
//! `cargo run -p oxabl_schema --example df_inventory -- a.df b.df`

use std::process::ExitCode;

use oxabl_common::FileId;
use oxabl_schema::{inventory, parse_df_tree};

fn main() -> ExitCode {
    let paths: Vec<String> = std::env::args().skip(1).collect();
    if paths.is_empty() {
        eprintln!("usage: df_inventory FILE.df...");
        return ExitCode::from(2);
    }
    let mut trees = Vec::with_capacity(paths.len());
    for path in &paths {
        match std::fs::read_to_string(path) {
            Ok(text) => trees.push(parse_df_tree(&text, FileId::new(1))),
            Err(error) => {
                eprintln!("{path}: {error}");
                return ExitCode::FAILURE;
            }
        }
    }
    let counts = inventory(&trees);
    println!("files: {}", trees.len());
    println!("\ndirectives (verb object count):");
    for (verb, object, count) in counts.directives() {
        println!("  {:<8} {:<10} {count}", verb.keyword(), object.keyword());
    }
    println!("\nattributes (verb object name count):");
    for (verb, object, name, count) in counts.attributes() {
        println!(
            "  {:<8} {:<10} {name:<22} {count}",
            verb.keyword(),
            object.keyword()
        );
    }
    println!("\nattributes the model does not read (object name count):");
    for (object, name, count) in counts.unread() {
        println!("  {:<10} {name:<22} {count}", object.keyword());
    }
    ExitCode::SUCCESS
}
