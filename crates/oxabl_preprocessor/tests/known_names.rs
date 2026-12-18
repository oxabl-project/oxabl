//! Which names the run knows, and so which skipped includes it has decided,
//! across the defines, undefines, include arguments and unread regions of
//! nested includes, with and without an unknown includer. Each row is a main
//! text, the text of `/inc/in.i`, the text of `/inc/two.i`, whether the
//! includer is unknown, and the `decided` flag of each skipped include that
//! the run lists. The main text, or the include it reads, ends with a probe,
//! `&IF "{&x}" = "a"`, over a branch that holds `{gone.i}`: it is decided only
//! when the value of `x` is known there. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig, StatedEnvironment};

type Row = (
    &'static str,
    &'static str,
    &'static str,
    bool,
    &'static [bool],
);

fn decided(main: &str, include: &str, second: &str, includer_unknown: bool) -> Vec<bool> {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/in.i"), include);
    fs.insert(PathBuf::from("/inc/two.i"), second);
    let config = PreprocessorConfig {
        stated: StatedEnvironment {
            opsys: true,
            window_system: true,
            batch_mode: true,
            process_architecture: true,
        },
        ..PreprocessorConfig::default()
    };
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .with_predefined(&config)
        .with_branch_tracking(true)
        .with_includer_unknown(includer_unknown)
        .process_named(FileId::new(1), "main.p", main)
        .unwrap()
        .skipped_includes
        .iter()
        .map(|skipped| skipped.decided)
        .collect()
}

const ROWS: &[Row] = &[
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n",
        "",
        false,
        &[true],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n",
        "",
        false,
        &[true],
    ),
    (
        "&SCOPED-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n",
        "",
        false,
        &[true],
    ),
    (
        "&SCOPED-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n&UNDEFINE x\n",
        "",
        false,
        &[true],
    ),
    (
        "&SCOPED-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x c\n&ENDIF\n",
        "",
        false,
        &[true],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&GLOBAL-DEFINE x c\n&ENDIF\n",
        "",
        false,
        &[false],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&UNDEFINE x\n&ENDIF\n",
        "",
        false,
        &[false],
    ),
    (
        "{in.i &x=b}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n",
        "",
        false,
        &[true],
    ),
    (
        "{in.i &x=b}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&GLOBAL-DEFINE x c\n",
        "",
        false,
        &[true],
    ),
    (
        "{in.i &x=a}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&GLOBAL-DEFINE x c\n",
        "",
        false,
        &[true],
    ),
    (
        "{in.i &x=a}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n",
        "",
        false,
        &[true],
    ),
    (
        "{in.i &x=a}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x c\n&ENDIF\n",
        "",
        false,
        &[true],
    ),
    (
        "{two.i &x=b}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "{in.i}\n",
        false,
        &[true],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "{in.i}\n",
        false,
        &[true],
    ),
    (
        "{two.i &x=b}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&GLOBAL-DEFINE x a\n{in.i}\n",
        false,
        &[true],
    ),
    (
        "{two.i &x=b}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x a\n{in.i}\n",
        false,
        &[],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n{in.i}\n",
        false,
        &[true],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n{in.i}\n",
        false,
        &[true],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x c\n&ENDIF\n{in.i}\n",
        false,
        &[false],
    ),
    (
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x a\n&ENDIF\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "",
        "",
        false,
        &[false],
    ),
    (
        "&GLOBAL-DEFINE x a\n&IF SEARCH(\"q\") = ? &THEN\n&UNDEFINE x\n&ENDIF\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "",
        "",
        false,
        &[],
    ),
    (
        "&GLOBAL-DEFINE x a\n&UNDEFINE x\n&GLOBAL-DEFINE x b\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "",
        "",
        false,
        &[true],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n",
        "",
        true,
        &[true],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n",
        "",
        true,
        &[false],
    ),
    (
        "&SCOPED-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n",
        "",
        true,
        &[false],
    ),
    (
        "&SCOPED-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n&UNDEFINE x\n",
        "",
        true,
        &[false],
    ),
    (
        "&SCOPED-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x c\n&ENDIF\n",
        "",
        true,
        &[true],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&GLOBAL-DEFINE x c\n&ENDIF\n",
        "",
        true,
        &[false],
    ),
    (
        "&GLOBAL-DEFINE x b\n{in.i}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&UNDEFINE x\n&ENDIF\n",
        "",
        true,
        &[false],
    ),
    (
        "{in.i &x=b}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n",
        "",
        true,
        &[false],
    ),
    (
        "{in.i &x=b}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&GLOBAL-DEFINE x c\n",
        "",
        true,
        &[false],
    ),
    (
        "{in.i &x=a}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&GLOBAL-DEFINE x c\n",
        "",
        true,
        &[false],
    ),
    (
        "{in.i &x=a}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n",
        "",
        true,
        &[false],
    ),
    (
        "{in.i &x=a}\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x c\n&ENDIF\n",
        "",
        true,
        &[false],
    ),
    (
        "{two.i &x=b}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "{in.i}\n",
        true,
        &[false],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "{in.i}\n",
        true,
        &[false],
    ),
    (
        "{two.i &x=b}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&GLOBAL-DEFINE x a\n{in.i}\n",
        true,
        &[false],
    ),
    (
        "{two.i &x=b}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x a\n{in.i}\n",
        true,
        &[],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&SCOPED-DEFINE x c\n{in.i}\n",
        true,
        &[true],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&UNDEFINE x\n{in.i}\n",
        true,
        &[false],
    ),
    (
        "{two.i &x=a}\n",
        "&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x c\n&ENDIF\n{in.i}\n",
        true,
        &[false],
    ),
    (
        "&IF SEARCH(\"q\") = ? &THEN\n&SCOPED-DEFINE x a\n&ENDIF\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "",
        "",
        true,
        &[false],
    ),
    (
        "&GLOBAL-DEFINE x a\n&IF SEARCH(\"q\") = ? &THEN\n&UNDEFINE x\n&ENDIF\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "",
        "",
        true,
        &[],
    ),
    (
        "&GLOBAL-DEFINE x a\n&UNDEFINE x\n&GLOBAL-DEFINE x b\n&IF \"{&x}\" = \"a\" &THEN\n{gone.i}\n&ENDIF\n",
        "",
        "",
        true,
        &[true],
    ),
];

#[test]
fn a_name_is_known_where_the_run_defined_it_and_nothing_unread_could_have() {
    for (main, include, second, unknown, want) in ROWS {
        assert_eq!(
            decided(main, include, second, *unknown),
            *want,
            "main {main:?}, in.i {include:?}, two.i {second:?}, includer unknown: {unknown}"
        );
    }
}
