//! A project with the databases `dba` and `dbb`, each with a table `acct` and a
//! sequence, for the tests that ask every output about such a project.

use std::fs;
use std::path::{Path, PathBuf};

use tempfile::TempDir;

/// The sources of the fixture.
pub const SOURCES: &[&str] = &[
    "src/read.p",
    "src/write.p",
    "src/names.p",
    "app/Accounts.cls",
    "inc/defs.i",
];

/// The schema files, in the order of `[workspace.schema] files`.
pub const SCHEMA_FILES: &[&str] = &["schema/dba.df", "schema/dbb.df", "schema/later.df"];

pub const DBA: &str = r#"ADD SEQUENCE "seqa"
  INITIAL 0
  INCREMENT 1

ADD TABLE "acct"
  AREA "Data"

ADD FIELD "ka" OF "acct" AS integer
  FORMAT "9"
  ORDER 10

ADD FIELD "cname" OF "acct" AS character
  FORMAT "x(8)"
  ORDER 20

ADD INDEX "kaidx" ON "acct"
  AREA "Data"
  PRIMARY
  UNIQUE
  INDEX-FIELD "ka" ASCENDING

ADD TABLE "onlya"
  AREA "Data"

ADD FIELD "oa" OF "onlya" AS integer
  FORMAT "9"
  ORDER 10
"#;

pub const DBB: &str = r#"ADD SEQUENCE "seqb"
  INITIAL 0
  INCREMENT 1

ADD TABLE "acct"
  AREA "Data"

ADD FIELD "ka" OF "acct" AS integer
  FORMAT "9"
  ORDER 10

ADD FIELD "kb" OF "acct" AS integer
  FORMAT "9"
  ORDER 20

ADD INDEX "kbidx" ON "acct"
  AREA "Data"
  PRIMARY
  INDEX-FIELD "kb" ASCENDING

ADD TABLE "onlyb"
  AREA "Data"

ADD FIELD "ob" OF "onlyb" AS integer
  FORMAT "9"
  ORDER 10
"#;

const DEFS: &str = "DEFINE TEMP-TABLE ttAcct NO-UNDO LIKE dba.acct.\n\
                    DEFINE VARIABLE vKb LIKE dbb.acct.kb NO-UNDO.\n";

const READ: &str = r#"{inc/defs.i}
DEFINE BUFFER bacct FOR dbb.acct.
DEFINE VARIABLE iNext AS INTEGER NO-UNDO.

FIND FIRST dba.acct NO-LOCK NO-ERROR.
IF AVAILABLE dba.acct THEN DISPLAY dba.acct.ka dba.acct.cname.
FOR EACH dbb.acct NO-LOCK, FIRST dba.acct NO-LOCK WHERE dba.acct.ka = dbb.acct.ka:
    DISPLAY dbb.acct.kb.
END.
FIND FIRST bacct NO-LOCK WHERE bacct.kb = vKb NO-ERROR.
iNext = NEXT-VALUE(seqa, dba) + CURRENT-VALUE(seqb, dbb).
"#;

const WRITE: &str = r#"DO TRANSACTION:
    CREATE dba.acct.
    ASSIGN dba.acct.ka = 1.
END.
FOR EACH dbb.acct EXCLUSIVE-LOCK:
    dbb.acct.kb = 2.
    DELETE dbb.acct.
END.
RUN src/read.p.
"#;

/// A plain `acct` names a table of each database.
const NAMES: &str = "FIND FIRST acct NO-LOCK NO-ERROR.\n\
                     FIND FIRST onlya NO-LOCK NO-ERROR.\n\
                     DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
                     iCount = iCount + 1.\n";

const ACCOUNTS: &str = r#"CLASS app.Accounts:
    METHOD PUBLIC INTEGER Latest():
        DEFINE BUFFER bacct FOR dba.acct.
        FIND LAST bacct NO-LOCK NO-ERROR.
        IF AVAILABLE bacct THEN RETURN bacct.ka.
        FIND LAST dbb.acct NO-LOCK NO-ERROR.
        RETURN (IF AVAILABLE dbb.acct THEN dbb.acct.kb ELSE 0).
    END METHOD.
END CLASS.
"#;

const CONFIG: &str = r#"[workspace]
name = "two-databases"

[workspace.sources]
include_paths = ["."]

[workspace.lint]
enable = ["style", "strict", "schema"]

[workspace.preprocessor]
proversion = "12.8"
opsys = "UNIX"
window-system = "TTY"
databases = ["dba", "dbb"]

[workspace.schema]
files = ["schema/dba.df", "schema/dbb.df", "schema/later.df"]

[workspace.schema.database]
"schema/later.df" = "dba"
"#;

pub struct TwoDatabases {
    root: PathBuf,
    _dir: TempDir,
}

impl TwoDatabases {
    /// The project, whose `schema/later.df` holds nothing.
    pub fn new() -> TwoDatabases {
        let dir = TempDir::new().expect("a temporary directory");
        let root = oxabl_common::canonical_path(dir.path())
            .expect("the directory exists")
            .join("ws");
        let project = TwoDatabases { root, _dir: dir };
        for (name, text) in [
            ("oxabl.toml", CONFIG),
            ("schema/dba.df", DBA),
            ("schema/dbb.df", DBB),
            ("schema/later.df", ".\n"),
            ("inc/defs.i", DEFS),
            ("src/read.p", READ),
            ("src/write.p", WRITE),
            ("src/names.p", NAMES),
            ("app/Accounts.cls", ACCOUNTS),
        ] {
            project.write(name, text);
        }
        project
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    /// The path of `name`, written with `/`, in the form of the system.
    pub fn path(&self, name: &str) -> PathBuf {
        name.split('/')
            .fold(self.root.clone(), |path, part| path.join(part))
    }

    pub fn read(&self, name: &str) -> String {
        fs::read_to_string(self.path(name)).unwrap_or_else(|e| panic!("cannot read {name}: {e}"))
    }

    pub fn write(&self, name: &str, text: &str) {
        let path = self.path(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    /// A change of each database: `dba` drops its `acct`, which the code uses,
    /// and the field `kb` of the `acct` of `dbb` gets another type.
    pub fn change_the_schema(&self) {
        self.write("schema/later.df", "DROP TABLE \"acct\"\n\n.\n");
        let retyped = DBB.replace(
            "\"kb\" OF \"acct\" AS integer",
            "\"kb\" OF \"acct\" AS character",
        );
        assert_ne!(retyped, DBB, "the field is retyped");
        self.write("schema/dbb.df", &retyped);
    }
}
