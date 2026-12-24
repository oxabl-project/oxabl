//! The whole output of `oxabl doc --json` for a workspace that has each kind of
//! item of the model. `OXABL_BLESS=1` writes `tests/fixtures/doc_model.json`
//! again: read the difference before you keep it.
//!
//! All fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"doc\"\n[workspace.sources]\n\
                      include_paths = [\"src\"]\n[workspace.schema]\nfiles = [\"db.df\"]\n\
                      [routes]\nhandlers = [\"web\"]\nproperties = [\"conf/openedge.properties\"]\n\
                      [[routes.convention]]\nprogram = \"{name}.p\"\nuri = \"/run/{name}\"\n\
                      methods = [\"GET\"]\n";

const SCHEMA: &str = r#"ADD TABLE "Customer"
ADD FIELD "CustNum" OF "Customer" AS integer
  FORMAT ">>>>9"
  LABEL "Cust Num"
  ORDER 10
ADD FIELD "Name" OF "Customer" AS character
  ORDER 20
ADD INDEX "CustNum" ON "Customer"
  UNIQUE
  PRIMARY
  INDEX-FIELD "CustNum" ASCENDING
"#;

const FILES: [(&str, &str); 10] = [
    ("src/acme/state.i", STATE),
    ("src/acme/IGreets.cls", INTERFACE),
    ("src/acme/Base.cls", BASE),
    ("src/acme/Color.cls", ENUM),
    ("src/acme/Greeter.cls", CLASS),
    ("src/run.p", PROCEDURE),
    (
        "src/view.w",
        "DEFINE INPUT PARAMETER pTitle AS CHARACTER NO-UNDO.\n",
    ),
    ("src/acme/Orders.cls", HANDLER),
    ("web/shop.handlers", HANDLERS),
    ("conf/openedge.properties", PROPERTIES),
];

const HANDLER: &str = "CLASS acme.Orders INHERITS OpenEdge.Web.WebHandler:\n  \
                       METHOD OVERRIDE PROTECTED INTEGER HandleGet(\
                       INPUT req AS OpenEdge.Web.IWebRequest):\n    RETURN 0.\n  END METHOD.\n\
                       END CLASS.\n";

const HANDLERS: &str = r#"{
  "version": "2.0",
  "serviceName": "shop",
  "handlers": [
    {"uri": "/orders/{id:[0-9]+}", "class": "acme.Orders", "methods": ["GET", "PUT"], "enabled": false},
    {"uri": "/gone", "class": "acme.Gone"},
    {"uri": "/no-class"}
  ]
}
"#;

const PROPERTIES: &str = "[pas.store.WEB]\nhandler1=acme.Orders: /legacy\n\
                          defaultHandler=${WEB.defaultHandler}\n";

const STATE: &str = "/** The state of a greeter. */\n\
                     &IF DEFINED(note) = 0 &THEN\n&SCOPED-DEFINE note none\n&ENDIF\n\
                     DEFINE VARIABLE {1} AS CHARACTER NO-UNDO INITIAL \"{&note}\".\n";

const INTERFACE: &str = "INTERFACE acme.IGreets:\n  \
                         METHOD PUBLIC CHARACTER Greet(INPUT who AS CHARACTER).\nEND INTERFACE.\n";

const BASE: &str = "CLASS acme.Base ABSTRACT:\n  \
                    METHOD PUBLIC ABSTRACT VOID Run().\nEND CLASS.\n";

const ENUM: &str = "ENUM acme.Color FLAGS:\n  DEFINE ENUM\n    /** Like blood. */\n    \
                    Red Green = 4 Blue.\nEND ENUM.\n";

const CLASS: &str = r#"/// Greets [who is there] with a [Color], by [Greeter:Greet].
CLASS acme.Greeter INHERITS acme.Base IMPLEMENTS acme.IGreets FINAL SERIALIZABLE:
  {acme/state.i mName}

  DEFINE TEMP-TABLE ttCust NO-UNDO NAMESPACE-URI "urn:acme" SERIALIZE-NAME "customers"
    FIELD num LIKE Customer.CustNum SERIALIZE-NAME "id" /** The key. */
    FIELD tags AS CHARACTER EXTENT 2 INITIAL ["a", "b"] SERIALIZE-HIDDEN
    FIELD note AS CHARACTER FORMAT "x(20)" LABEL "Note" XML-NODE-TYPE "ATTRIBUTE" XML-NODE-NAME "memo"
    INDEX byNum IS PRIMARY UNIQUE num DESCENDING.
  DEFINE TEMP-TABLE ttOrder NO-UNDO LIKE Customer USE-INDEX CustNum
    FIELD ordNum AS INTEGER.
  DEFINE DATASET dsCust SERIALIZE-NAME "orders" FOR ttCust, ttOrder
    DATA-RELATION byCust FOR ttCust, ttOrder RELATION-FIELDS(num, CustNum) NESTED FOREIGN-KEY-HIDDEN.
  DEFINE BUFFER bCust FOR ttCust.

  DEFINE PUBLIC EVENT Greeted SIGNATURE VOID (INPUT who AS CHARACTER).
  DEFINE PUBLIC STATIC PROPERTY Count AS INTEGER NO-UNDO GET. PRIVATE SET.

  CONSTRUCTOR PUBLIC Greeter(INPUT pName AS CHARACTER):
  END CONSTRUCTOR.

  /**
   * Says hello.
   *
   * @param who the name
   * @param nobody there is no such parameter
   * @return the greeting
   * @throws Progress.Lang.AppError when it cannot
   * @author somebody
   */
  @openapi.openedge.export(type="REST", path="/greet").
  @Deprecated(since="2.0", message="Use [Run].").
  METHOD PUBLIC CHARACTER Greet(INPUT who AS CHARACTER):
    RETURN who.
  END METHOD.

  METHOD PUBLIC OVERRIDE VOID Run():
  END METHOD.

  METHOD PROTECTED VOID Fill(INPUT-OUTPUT TABLE ttCust BY-REFERENCE,
      OUTPUT DATASET-HANDLE hData BIND, INPUT totals AS DECIMAL EXTENT,
      INPUT TABLE-HANDLE hTable APPEND):
  END METHOD.
END CLASS.
"#;

const PROCEDURE: &str = r#"DEFINE INPUT PARAMETER pId AS INTEGER NO-UNDO.
DEFINE OUTPUT PARAMETER TABLE FOR ttOut.
DEFINE NEW GLOBAL SHARED VARIABLE gName AS CHARACTER NO-UNDO.
DEFINE SHARED STREAM sOut.
DEFINE TEMP-TABLE ttOut NO-UNDO LIKE Customer.
DEFINE TEMP-TABLE ttLost NO-UNDO LIKE Missing.

FUNCTION total RETURNS DECIMAL (INPUT pId AS INTEGER) FORWARD.
FUNCTION other RETURNS CHARACTER () IN SUPER.
FUNCTION far RETURNS LOGICAL (INPUT x AS INTEGER) MAP TO near IN hProc.

PROCEDURE save PRIVATE:
  /*------------------------------------------------------------------------------
    Purpose: Saves the name.
    Parameters:  <none>
  ------------------------------------------------------------------------------*/
  DEFINE INPUT PARAMETER pName AS CHARACTER NO-UNDO.
END PROCEDURE.

PROCEDURE beep EXTERNAL "kernel32.dll" ORDINAL 4 PERSISTENT:
  DEFINE INPUT PARAMETER freq AS LONG.
END PROCEDURE.

FUNCTION total RETURNS DECIMAL:
  RETURN 0.0.
END FUNCTION.

{acme/gone.i}
"#;

fn write(path: &Path, contents: &str) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, contents).unwrap();
}

#[test]
fn the_output_for_each_kind_of_item_is_the_committed_one() {
    let dir = TempDir::new().unwrap();
    write(&dir.path().join("oxabl.toml"), CONFIG);
    write(&dir.path().join("db.df"), SCHEMA);
    for (path, text) in FILES {
        write(&dir.path().join(path), text);
    }
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["doc", "--json"])
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(0), "{stderr}");
    let actual = String::from_utf8(output.stdout).expect("stdout is UTF-8");

    let committed = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/doc_model.json");
    let parse = |json: &str| serde_json::from_str::<Value>(json).unwrap();
    if std::env::var_os("OXABL_BLESS").is_some() {
        // Indented, so that a change of the file can be read.
        let mut text = serde_json::to_string_pretty(&parse(&actual)).unwrap();
        text.push('\n');
        fs::write(&committed, text).unwrap();
    }
    let expected = fs::read_to_string(&committed).unwrap();
    assert!(
        parse(&actual) == parse(&expected),
        "the output differs from {}:\n{actual}",
        committed.display()
    );
}
