use std::path::Path;

use oxabl_apimodel::ApiModel;

const SCHEMA: &str = "schema/api-model.schema.json";

#[test]
fn the_committed_schema_is_the_schema_of_the_types() {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join(SCHEMA);
    let schema = ApiModel::json_schema().unwrap_or_else(|e| panic!("{e}"));
    if std::env::var_os("OXABL_BLESS").is_some() {
        std::fs::write(&path, &schema).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    }
    let committed =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    assert_eq!(
        committed.replace("\r\n", "\n"),
        schema,
        "{SCHEMA} differs from the types; run `OXABL_BLESS=1 cargo test -p oxabl_apimodel`, \
         and raise FORMAT_VERSION if a field or a value was removed or changed"
    );
}

#[test]
fn a_model_is_valid_against_the_schema() {
    let model = crate::model(&[
        (
            "src/acme/A.cls",
            "@Tag(a = \"b\").\nCLASS acme.A INHERITS acme.B:\n  {acme/m.i x}\n  {acme/gone.i}\n  \
             DEFINE PUBLIC PROPERTY P AS CHARACTER EXTENT 2 GET. SET.\n  \
             METHOD PUBLIC VOID Run(INPUT TABLE-HANDLE h BIND):\n  END METHOD.\nEND CLASS.\n",
        ),
        (
            "src/acme/m.i",
            "&GLOBAL-DEFINE n 1\nDEFINE VARIABLE m{1} AS INTEGER.\n",
        ),
        (
            "src/acme/E.cls",
            "ENUM acme.E:\n  DEFINE ENUM One = 1.\nEND ENUM.\n",
        ),
        (
            "src/acme/run.p",
            "DEFINE INPUT PARAMETER pId AS INTEGER.\nDEFINE NEW SHARED VARIABLE g AS DATE.\n\
             PROCEDURE ext EXTERNAL \"a.dll\" ORDINAL 2:\nEND.\n\
             FUNCTION f RETURNS INTEGER EXTENT 2 () IN SUPER.\n\
             DEFINE TEMP-TABLE ttA SERIALIZE-NAME \"a\" FIELD n AS INTEGER INITIAL 1 INDEX i n.\n\
             DEFINE TEMP-TABLE ttB LIKE ttA FIELD m LIKE ttA.n.\n\
             DEFINE DATASET ds FOR ttA, ttB DATA-RELATION FOR ttA, ttB RELATION-FIELDS (n, n).\n",
        ),
    ]);
    assert_eq!((model.types.len(), model.includes.len()), (2, 1));
    assert_eq!(model.programs.len(), 1);
    let mut schemas = boon::Schemas::new();
    let mut compiler = boon::Compiler::new();
    let schema = ApiModel::json_schema().unwrap_or_else(|e| panic!("{e}"));
    let schema = serde_json::from_str(&schema).unwrap_or_else(|e| panic!("{e}"));
    compiler
        .add_resource("schema.json", schema)
        .unwrap_or_else(|e| panic!("{e}"));
    let compiled = compiler
        .compile("schema.json", &mut schemas)
        .unwrap_or_else(|e| panic!("{e}"));
    let value = serde_json::to_value(&model).unwrap_or_else(|e| panic!("{e}"));
    if let Err(error) = schemas.validate(&value, compiled) {
        panic!("{error}");
    }
}
