use crate::model_of;

/// Many classes that inherit each other and include the same files.
fn files() -> Vec<(String, String)> {
    let mut files = vec![
        (
            "src/acme/shared.i".to_string(),
            "DEFINE VARIABLE m{1} AS INTEGER.\n".to_string(),
        ),
        (
            "src/acme/inner.i".to_string(),
            "{acme/shared.i {1}}\n".to_string(),
        ),
    ];
    for n in 0..40 {
        let base = (n + 1) % 40;
        files.push((
            format!("src/acme/C{n}.cls"),
            format!(
                "CLASS acme.C{n} INHERITS acme.C{base}:\n  {{acme/inner.i {n}}}\n  \
                 METHOD PUBLIC VOID Run():\n  END METHOD.\nEND CLASS.\n"
            ),
        ));
    }
    for n in 0..20 {
        files.push((
            format!("src/acme/run{n}.p"),
            format!(
                "DEFINE INPUT PARAMETER p AS INTEGER.\n{{acme/inner.i {n}}}\n\
                 PROCEDURE a:\nEND.\nFUNCTION b RETURNS INTEGER () IN SUPER.\n\
                 DEFINE TEMP-TABLE ttA FIELD f AS DATE FIELD g AS DATE INDEX i f INDEX j g.\n\
                 DEFINE TEMP-TABLE ttB LIKE ttA.\nDEFINE DATASET ds FOR ttA, ttB.\n"
            ),
        ));
    }
    files
}

fn json(files: &[(String, String)], threads: usize) -> String {
    let files: Vec<(&str, &str)> = files
        .iter()
        .map(|(path, text)| (path.as_str(), text.as_str()))
        .collect();
    model_of(&files, threads)
        .to_json()
        .unwrap_or_else(|e| panic!("{e}"))
}

#[test]
fn the_bytes_do_not_depend_on_file_order_or_threads() {
    let mut files = files();
    let one = json(&files, 1);
    assert_eq!(one, json(&files, 8));
    files.reverse();
    assert_eq!(one, json(&files, 3));
    files.rotate_left(17);
    assert_eq!(one, json(&files, 8));
}
