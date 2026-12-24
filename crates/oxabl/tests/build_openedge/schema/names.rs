//! The names and ABL texts that a schema image of a real AVM reports, which a
//! compile key of the schema that a unit uses reads.

use std::fs;
use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::schema_use::TableNames;
use oxabl::build::scratch::ScratchDb;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, Load, PoolSpec, SchemaDir};

use crate::common::openedge::compile::{Options, compile_workspace_with};
use crate::setup;

/// Long enough for a load of a small schema and its image.
const TIMEOUT: Duration = Duration::from_secs(600);

/// The image holds every table with its fields in name order, and the text of
/// each validation expression and view-as phrase as the database keeps it: one
/// longer than the piece of a protocol line, and one that is not ASCII.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_image_names_the_tables_fields_and_texts() {
    let target = setup();
    let extra = super::scratch_section();
    let workspace = compile_workspace_with(
        &target,
        Options {
            extra,
            workers: 1,
            ..Options::default()
        },
    );
    let config = BuildWorkspace::open(Some(&workspace.host)).expect("a usable configuration");
    let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
    let dir = SchemaDir::new(&config.settings.state_dir, &config.settings.root, "names");
    dir.create().expect("the schema directory");

    let long = format!("name <> '{}'", "abcdefghij".repeat(450));
    let accented = "name <> 'é'";
    let df = format!(
        "ADD SEQUENCE \"next-num\"\n  INITIAL 0\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n\
         ADD TABLE \"zone\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"zone\"\n\n\
         ADD FIELD \"code\" OF \"zone\" AS character\n  FORMAT \"x(8)\"\n  ORDER 10\n\n\
         ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n  VALEXP \"name <> ''\"\n  VALMSG \"m\"\n  DUMP-NAME \"customer\"\n\n\
         ADD FIELD \"name\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n  VALEXP \"{long}\"\n  VALMSG \"m\"\n  VIEW-AS \"FILL-IN NATIVE SIZE 8 BY 1\"\n  ORDER 10\n\n\
         ADD FIELD \"balance\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n  VALEXP \"{accented}\"\n  VALMSG \"m\"\n  ORDER 20\n\n\
         .\nPSC\ncpstream=UTF-8\n.\n0000000000\n"
    );
    let scratch = ScratchDb::create(&config, &Cancel::new()).expect("a scratch database");
    let (mut pool, _, _) = scratch
        .start_worker(&spec, &Cancel::new())
        .expect("a scratch worker");
    let worker = &mut pool.workers_mut()[0];
    let ldb = worker.scratch_ldb().expect("a scratch worker").to_string();
    fs::write(dir.host_file("names.df"), df).expect("the file");
    let load = worker
        .load_df(&ldb, &dir.worker_file("names.df"), TIMEOUT)
        .expect("the load");
    assert!(matches!(load, Load::Loaded), "{load:?}");

    let images = pool.image(std::slice::from_ref(&ldb)).expect("an image");
    pool.shutdown();

    let names = &images[0].names;
    let table = |name: &str, fields: &[&str], expressions: &[&str]| TableNames {
        name: name.to_string(),
        fields: fields.iter().map(|field| field.to_string()).collect(),
        expressions: expressions.iter().map(|text| text.to_string()).collect(),
    };
    assert_eq!(names.sequences, ["next-num"]);
    assert_eq!(
        names.tables,
        [
            table(
                "customer",
                &["balance", "name"],
                &["name <> ''", accented, &long, "FILL-IN NATIVE SIZE 8 BY 1"],
            ),
            table("zone", &["code"], &[]),
        ]
    );
}
