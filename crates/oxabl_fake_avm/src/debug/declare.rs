//! The declarations of a source file that the fake's data model reads: variables, properties,
//! parameters, temp-tables, buffers and datasets. A small model of `DEFINE`, enough for the
//! programs of the tests; it is not the ABL grammar.

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Visibility {
    Public,
    Protected,
    Private,
}

impl Visibility {
    /// The access code that `GET-CLASS-INFO` writes.
    pub fn code(self) -> u8 {
        match self {
            Visibility::Public => 1,
            Visibility::Protected => 2,
            Visibility::Private => 4,
        }
    }
}

/// A `DEFINE VARIABLE` or `DEFINE PROPERTY`.
#[derive(Debug, Clone)]
pub struct Var {
    pub name: String,
    /// As written, in upper case for a built-in type.
    pub ty: String,
    /// 0 for a scalar.
    pub extent: usize,
    pub initial: Option<String>,
    pub visibility: Visibility,
    pub property: bool,
    /// The variable that the getter of a property counts its reads in: the property has
    /// `GET(): n = n + 1. RETURN n. END GET.`, and every read of it runs that block. The AVM
    /// runs a getter whenever a debugger reads the property, and a test reads the counter to
    /// show that a hover does not.
    pub getter_counter: Option<String>,
    /// The variable that the setter of a property counts its runs in (`SET(...): n = n + 1.`):
    /// an `assign` of the property runs it, and a test reads the counter to show that no
    /// request of the adapter did.
    pub setter_counter: Option<String>,
    pub unit: usize,
}

/// A `DEFINE ... PARAMETER`. `mode` is what `list parameters` writes: `INPUT`, `OUTPUT`,
/// `INPUT-OUTPUT`, `INPUT TABLE`, ...
#[derive(Debug, Clone)]
pub struct Param {
    pub mode: String,
    pub name: String,
    pub ty: String,
    pub extent: usize,
    pub unit: usize,
}

#[derive(Debug, Clone)]
pub struct Table {
    pub name: String,
    pub fields: Vec<(String, String)>,
}

/// An explicit buffer.
#[derive(Debug, Clone)]
pub struct Buffer {
    pub name: String,
    pub table: String,
}

#[derive(Debug, Clone)]
pub struct Dataset {
    pub name: String,
    pub tables: Vec<String>,
    pub relations: usize,
}

/// What `list buffers` shows, in the order of the definitions.
#[derive(Debug, Clone)]
pub enum BufferEntry {
    Implicit(String),
    Explicit { name: String, table: String },
}

#[derive(Debug, Default)]
pub struct Decls {
    pub vars: Vec<Var>,
    pub params: Vec<Param>,
    pub tables: Vec<Table>,
    pub buffers: Vec<Buffer>,
    pub datasets: Vec<Dataset>,
    pub buffer_order: Vec<BufferEntry>,
}

/// The type as `list variables` writes it: a built-in type in upper case, a class as written.
fn type_name(word: &str) -> String {
    let upper = word.to_ascii_uppercase();
    match upper.as_str() {
        "INTEGER" | "INT" | "INT64" | "DECIMAL" | "DEC" | "CHARACTER" | "CHAR" | "LOGICAL"
        | "DATE" | "HANDLE" | "LONGCHAR" => match upper.as_str() {
            "INT" => "INTEGER".to_string(),
            "DEC" => "DECIMAL".to_string(),
            "CHAR" => "CHARACTER".to_string(),
            _ => upper,
        },
        _ => word.to_string(),
    }
}

/// Whether a type name is a class and not a built-in type.
#[must_use]
pub fn is_class_type(ty: &str) -> bool {
    !matches!(
        ty,
        "INTEGER" | "INT64" | "DECIMAL" | "CHARACTER" | "LOGICAL" | "DATE" | "HANDLE" | "LONGCHAR"
    )
}

fn words_of(statement: &str) -> Vec<String> {
    let spaced = statement
        .replace('(', " ( ")
        .replace(')', " ) ")
        .replace(',', " , ");
    spaced.split_whitespace().map(str::to_string).collect()
}

fn find(words: &[String], keyword: &str) -> Option<usize> {
    words
        .iter()
        .position(|word| word.eq_ignore_ascii_case(keyword))
}

fn visibility_of(words: &[String]) -> Visibility {
    for word in words {
        match word.to_ascii_uppercase().as_str() {
            "PRIVATE" => return Visibility::Private,
            "PROTECTED" => return Visibility::Protected,
            "VARIABLE" | "VAR" | "PROPERTY" => break,
            _ => {}
        }
    }
    Visibility::Public
}

// `GET(): n = n + 1` in the words of a property: the name of the counter.
fn getter_counter(words: &[String]) -> Option<String> {
    block_counter(words, "GET")
}

// `SET(INPUT v AS INTEGER): n = n + 1` in the words of a property.
fn setter_counter(words: &[String]) -> Option<String> {
    block_counter(words, "SET")
}

fn block_counter(words: &[String], block: &str) -> Option<String> {
    let get = find(words, block)?;
    if words.get(get + 1).map(String::as_str) != Some("(") {
        return None;
    }
    let colon = words[get..].iter().position(|word| word == ":")? + get;
    match &words[colon + 1..] {
        [target, equals, source, plus, one, ..]
            if equals == "="
                && plus == "+"
                && one == "1"
                && target.eq_ignore_ascii_case(source) =>
        {
            Some(target.clone())
        }
        _ => None,
    }
}

fn parse_var(words: &[String], unit: usize) -> Option<Var> {
    let kind = find(words, "VARIABLE").or_else(|| find(words, "PROPERTY"))?;
    let name = words.get(kind + 1)?.clone();
    let ty = type_name(words.get(find(words, "AS")? + 1)?);
    let extent = match find(words, "EXTENT") {
        Some(at) => words
            .get(at + 1)
            .and_then(|word| word.parse::<usize>().ok())
            .unwrap_or(0),
        None => 0,
    };
    let initial = find(words, "INITIAL")
        .and_then(|at| words.get(at + 1))
        .cloned();
    Some(Var {
        name,
        ty,
        extent,
        initial,
        visibility: visibility_of(words),
        property: words[kind].eq_ignore_ascii_case("PROPERTY"),
        getter_counter: getter_counter(words),
        setter_counter: setter_counter(words),
        unit,
    })
}

fn parse_param(words: &[String], unit: usize) -> Option<Param> {
    let at = find(words, "PARAMETER")?;
    let mode = if at > 1 {
        words[1].to_ascii_uppercase()
    } else {
        "INPUT".to_string()
    };
    let next = words.get(at + 1)?;
    if next.eq_ignore_ascii_case("TABLE") {
        let name = words.get(at + 3)?.clone();
        return Some(Param {
            mode: format!("{mode} TABLE"),
            name,
            ty: "UNKNOWN".to_string(),
            extent: 0,
            unit,
        });
    }
    let ty = type_name(words.get(find(words, "AS")? + 1)?);
    let extent = find(words, "EXTENT")
        .and_then(|at| words.get(at + 1))
        .and_then(|word| word.parse::<usize>().ok())
        .unwrap_or(0);
    Some(Param {
        mode,
        name: next.clone(),
        ty,
        extent,
        unit,
    })
}

fn parse_table(words: &[String]) -> Option<Table> {
    let at = find(words, "TEMP-TABLE")?;
    let name = words.get(at + 1)?.clone();
    let mut fields = Vec::new();
    for (index, word) in words.iter().enumerate() {
        if word.eq_ignore_ascii_case("FIELD") {
            let field = words.get(index + 1)?.clone();
            let ty = type_name(words.get(index + 3)?);
            fields.push((field, ty));
        }
    }
    Some(Table { name, fields })
}

fn parse_dataset(words: &[String]) -> Option<Dataset> {
    let at = find(words, "DATASET")?;
    let name = words.get(at + 1)?.clone();
    let from = find(words, "FOR")? + 1;
    let end = find(words, "DATA-RELATION").unwrap_or(words.len());
    let tables = words[from..end]
        .iter()
        .filter(|word| *word != ",")
        .cloned()
        .collect();
    let relations = words
        .iter()
        .filter(|word| word.eq_ignore_ascii_case("DATA-RELATION"))
        .count();
    Some(Dataset {
        name,
        tables,
        relations,
    })
}

fn parse_buffer(words: &[String]) -> Option<Buffer> {
    let at = find(words, "BUFFER")?;
    let name = words.get(at + 1)?.clone();
    let table = words.get(find(words, "FOR")? + 1)?.clone();
    Some(Buffer { name, table })
}

impl Decls {
    /// Adds the parameters of a method or constructor header:
    /// `METHOD PUBLIC INTEGER Twice(INPUT pVal AS INTEGER):`.
    pub fn add_header(&mut self, header: &str, unit: usize) {
        let Some((_, rest)) = header.split_once('(') else {
            return;
        };
        let list = rest.rsplit_once(')').map_or(rest, |(list, _)| list);
        for part in list.split(',') {
            let words = words_of(part);
            let (mode, at) = match words.first().map(|word| word.to_ascii_uppercase()) {
                Some(mode) if matches!(mode.as_str(), "INPUT" | "OUTPUT" | "INPUT-OUTPUT") => {
                    (mode, 1)
                }
                _ => ("INPUT".to_string(), 0),
            };
            let (Some(name), Some(ty)) = (
                words.get(at),
                find(&words, "AS").and_then(|a| words.get(a + 1)),
            ) else {
                continue;
            };
            let extent = find(&words, "EXTENT")
                .and_then(|e| words.get(e + 1))
                .and_then(|word| word.parse().ok())
                .unwrap_or(0);
            self.params.push(Param {
                mode,
                name: name.clone(),
                ty: type_name(ty),
                extent,
                unit,
            });
        }
    }

    /// Adds the declaration that one statement makes, if it is one. `unit` is the unit that the
    /// statement is in.
    pub fn add(&mut self, statement: &str, unit: usize) {
        let words = words_of(statement.trim_end().trim_end_matches('.'));
        let first = words.first().map(|word| word.to_ascii_uppercase());
        if !matches!(first.as_deref(), Some("DEFINE" | "DEF")) {
            return;
        }
        if find(&words, "PARAMETER").is_some() && find(&words, "BUFFER").is_none() {
            self.params.extend(parse_param(&words, unit));
        } else if find(&words, "TEMP-TABLE").is_some() {
            if let Some(table) = parse_table(&words) {
                self.buffer_order
                    .push(BufferEntry::Implicit(table.name.clone()));
                self.tables.push(table);
            }
        } else if find(&words, "DATASET").is_some() {
            self.datasets.extend(parse_dataset(&words));
        } else if find(&words, "BUFFER").is_some() {
            if let Some(buffer) = parse_buffer(&words) {
                self.buffer_order.push(BufferEntry::Explicit {
                    name: buffer.name.clone(),
                    table: buffer.table.clone(),
                });
                self.buffers.push(buffer);
            }
        } else {
            self.vars.extend(parse_var(&words, unit));
        }
    }

    #[must_use]
    pub fn table(&self, name: &str) -> Option<&Table> {
        self.tables
            .iter()
            .find(|table| table.name.eq_ignore_ascii_case(name))
    }

    /// The temp-table that a buffer name stands for: the table itself or an explicit buffer.
    #[must_use]
    pub fn table_of_buffer(&self, name: &str) -> Option<&Table> {
        if let Some(table) = self.table(name) {
            return Some(table);
        }
        let buffer = self
            .buffers
            .iter()
            .find(|buffer| buffer.name.eq_ignore_ascii_case(name))?;
        self.table(&buffer.table)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decls(lines: &[&str]) -> Decls {
        let mut decls = Decls::default();
        for line in lines {
            decls.add(line, 0);
        }
        decls
    }

    #[test]
    fn a_variable_has_a_type_an_extent_and_an_initial_value() {
        let decls = decls(&[
            "DEFINE VARIABLE aInt AS integer NO-UNDO EXTENT 3.",
            "DEFINE PRIVATE VARIABLE cText AS CHARACTER NO-UNDO INITIAL \"x\".",
            "DEFINE PUBLIC PROPERTY Memo AS CHARACTER NO-UNDO GET.",
            "DEFINE VARIABLE oKid AS Child NO-UNDO.",
            "DEFINE PUBLIC PROPERTY Hits AS INTEGER NO-UNDO GET(): Runs = Runs + 1.",
        ]);
        assert_eq!(decls.vars[4].getter_counter.as_deref(), Some("Runs"));
        assert_eq!(decls.vars[2].getter_counter, None);
        assert_eq!(decls.vars[0].ty, "INTEGER");
        assert_eq!(decls.vars[0].extent, 3);
        assert_eq!(decls.vars[1].visibility, Visibility::Private);
        assert_eq!(decls.vars[1].initial.as_deref(), Some("\"x\""));
        assert!(decls.vars[2].property);
        assert!(is_class_type(&decls.vars[3].ty));
    }

    #[test]
    fn parameters_tables_and_datasets() {
        let decls = decls(&[
            "DEFINE INPUT PARAMETER ipName AS CHARACTER NO-UNDO.",
            "DEFINE OUTPUT PARAMETER opNum AS INTEGER NO-UNDO.",
            "DEFINE INPUT PARAMETER TABLE FOR ttOrder.",
            "DEFINE TEMP-TABLE ttOrder NO-UNDO FIELD ordNum AS INTEGER FIELD ordName AS CHARACTER INDEX ix1 IS PRIMARY ordNum.",
            "DEFINE BUFFER bOrder FOR ttOrder.",
            "DEFINE DATASET dsOrder FOR ttOrder, ttLine DATA-RELATION dr FOR ttOrder, ttLine RELATION-FIELDS (a, a).",
        ]);
        let modes: Vec<&str> = decls.params.iter().map(|p| p.mode.as_str()).collect();
        assert_eq!(modes, ["INPUT", "OUTPUT", "INPUT TABLE"]);
        assert_eq!(decls.params[2].name, "ttOrder");
        assert_eq!(decls.tables[0].fields.len(), 2);
        assert_eq!(
            decls.table_of_buffer("bOrder").map(|t| t.name.as_str()),
            Some("ttOrder")
        );
        assert_eq!(decls.datasets[0].tables, ["ttOrder", "ttLine"]);
        assert_eq!(decls.datasets[0].relations, 1);
    }
}
