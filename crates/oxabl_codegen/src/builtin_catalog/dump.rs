//! The reader of the reflection dump (`docs/design/builtin-catalog.md`, "The dump").
//!
//! The reader checks the form of each line and nothing else: it does not
//! know which class names exist and it does not read type parameters. A
//! failure names the line of the dump.

/// A dump above this size is refused: the real one is about 2 MiB.
pub const MAX_DUMP_BYTES: usize = 64 << 20;
/// The depth of `A<B<C>>` in a class name.
const MAX_NESTING: usize = 8;
/// The number of arguments of one generic instance.
const MAX_ARGS: usize = 8;

/// The reflected name of each data type and the ABL word that the catalog writes for it.
const DATA_TYPES: &[(&str, &str)] = &[
    ("AnyType", "ANY"),
    ("Buffer", "BUFFER"),
    ("Byte", "BYTE"),
    ("Character", "CHARACTER"),
    ("COMHandle", "COM-HANDLE"),
    ("DataSet", "DATASET"),
    ("DataSetHandle", "DATASET-HANDLE"),
    ("Date", "DATE"),
    ("DateTime", "DATETIME"),
    ("DateTimeTZ", "DATETIME-TZ"),
    ("Decimal", "DECIMAL"),
    ("Double", "DOUBLE"),
    ("Float", "FLOAT"),
    ("Handle", "HANDLE"),
    ("Int64", "INT64"),
    ("Integer", "INTEGER"),
    ("Logical", "LOGICAL"),
    ("Longchar", "LONGCHAR"),
    ("Memptr", "MEMPTR"),
    ("Raw", "RAW"),
    ("Recid", "RECID"),
    ("Rowid", "ROWID"),
    ("Short", "SHORT"),
    ("SingleCharacter", "SINGLE-CHARACTER"),
    ("Table", "TABLE"),
    ("TableHandle", "TABLE-HANDLE"),
    ("UnsignedByte", "UNSIGNED-BYTE"),
    ("UnsignedInt", "UNSIGNED-INT"),
    ("UnsignedInt64", "UNSIGNED-INT64"),
    ("UnsignedShort", "UNSIGNED-SHORT"),
    ("Void", "VOID"),
];

const TYPE_FLAGS: &[&str] = &[
    "abstract",
    "final",
    "flagsenum",
    "generic",
    "serializable",
    "statics",
    "instantiable",
];
const MEMBER_FLAGS: &[&str] = &["static", "abstract", "final", "override"];

pub fn fold(text: &str) -> String {
    text.to_ascii_lowercase()
}

pub fn fail<T>(line: usize, message: impl std::fmt::Display) -> Result<T, String> {
    Err(format!("line {line}: {message}"))
}

/// A value with the line of the dump that it came from. Two values are equal
/// when their contents are equal: the line is only for messages.
#[derive(Clone, Debug)]
pub struct Located<T> {
    pub line: usize,
    pub value: T,
}

impl<T: PartialEq> PartialEq for Located<T> {
    fn eq(&self, other: &Self) -> bool {
        self.value == other.value
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Form {
    Plain,
    Bare,
    ClosedA,
    ClosedB,
    Closure,
}

/// A class name with its type arguments. `Param` is made by the generic rule
/// only; the reader makes `Class`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Node {
    Class { name: String, args: Vec<Node> },
    Param(usize),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Extent {
    Scalar,
    Fixed(u32),
    Indeterminate,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Data {
    Word(&'static str),
    Object,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Ty {
    pub data: Data,
    /// The class of an `Object`; `None` for every other data type.
    pub class: Option<Node>,
    pub extent: Extent,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Flags {
    pub is_static: bool,
    pub is_abstract: bool,
    pub is_final: bool,
    pub is_override: bool,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Access {
    Public,
    Protected,
    Private,
    PackageProtected,
    PackagePrivate,
}

impl Access {
    fn parse(line: usize, text: &str) -> Result<Access, String> {
        match text {
            "Public" => Ok(Access::Public),
            "Protected" => Ok(Access::Protected),
            "Private" => Ok(Access::Private),
            "Package-Protected" => Ok(Access::PackageProtected),
            "Package-Private" => Ok(Access::PackagePrivate),
            _ => fail(line, format!("`{text}` is not an access mode")),
        }
    }

    pub fn word(self) -> &'static str {
        match self {
            Access::Public => "public",
            Access::Protected => "protected",
            Access::Private => "private",
            Access::PackageProtected => "package-protected",
            Access::PackagePrivate => "package-private",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Mode {
    /// `input`, `output`, `input-output` or `buffer` (no mode).
    pub direction: &'static str,
    pub append: bool,
    pub bind: bool,
    pub by_reference: bool,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Param {
    pub mode: Mode,
    pub name: String,
    pub ty: Ty,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub enum MemberKind {
    Constructor,
    Method,
    Property,
    Event,
    Variable,
}

impl MemberKind {
    pub fn word(self) -> &'static str {
        match self {
            MemberKind::Constructor => "constructor",
            MemberKind::Method => "method",
            MemberKind::Property => "property",
            MemberKind::Event => "event",
            MemberKind::Variable => "variable",
        }
    }

    fn parse(line: usize, text: &str) -> Result<MemberKind, String> {
        [
            MemberKind::Constructor,
            MemberKind::Method,
            MemberKind::Property,
            MemberKind::Event,
            MemberKind::Variable,
        ]
        .into_iter()
        .find(|kind| kind.word() == text)
        .map_or_else(|| fail(line, format!("`{text}` is not a member kind")), Ok)
    }
}

/// One member line. A constructor has no name worth keeping: its name is the
/// name that the line gives, and the catalog does not write it.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Member {
    pub kind: MemberKind,
    pub name: String,
    pub access: Access,
    pub flags: Flags,
    /// The return type of a method, the type of a property or a variable.
    pub ty: Option<Ty>,
    pub params: Vec<Param>,
    pub getter: Option<Access>,
    pub setter: Option<Access>,
}

/// A private or package member: the catalog keeps its name and access only.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Hidden {
    pub kind: MemberKind,
    pub name: String,
    pub access: Access,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum TypeKind {
    Class,
    Interface,
    Enum,
}

impl TypeKind {
    pub fn word(self) -> &'static str {
        match self {
            TypeKind::Class => "class",
            TypeKind::Interface => "interface",
            TypeKind::Enum => "enum",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct TypeFlags {
    pub is_abstract: bool,
    pub is_final: bool,
    pub flags_enum: bool,
    pub generic: bool,
}

/// One `TYPE` line with the lines that follow it.
#[derive(Clone, Debug)]
pub struct Reflected {
    /// The line of the TYPE line.
    pub line: usize,
    /// The name of the type without arguments.
    pub name: String,
    /// The arguments in the name of a closed run.
    pub name_args: Vec<Node>,
    pub kind: TypeKind,
    pub flags: TypeFlags,
    pub super_class: Option<Located<Node>>,
    pub implements: Vec<Located<Node>>,
    pub enum_values: Vec<(String, i64)>,
    pub members: Vec<Located<Member>>,
    pub hidden: Vec<Located<Hidden>>,
}

pub enum Outcome {
    Loaded(Box<Reflected>),
    NotLoaded(u32),
}

/// One `REQUEST` line and its result.
pub struct Group {
    pub line: usize,
    /// The name as asked, with the documented parameters of a generic type.
    pub requested: String,
    pub form: Form,
    pub outcome: Located<Outcome>,
}

pub struct Dump {
    pub openedge: String,
    pub proversion: String,
    pub groups: Vec<Group>,
}

struct Pending {
    line: usize,
    requested: String,
    form: Form,
    outcome: Option<Located<Outcome>>,
}

#[derive(Default)]
struct Header {
    openedge: Option<String>,
    proversion: Option<String>,
    propath: bool,
}

struct Reader {
    header: Header,
    groups: Vec<Group>,
    pending: Option<Pending>,
    type_lines: usize,
    end: Option<usize>,
}

/// Read a whole dump. The first failure ends the read.
pub fn read(text: &str) -> Result<Dump, String> {
    if text.len() > MAX_DUMP_BYTES {
        return fail(1, format!("the dump is larger than {MAX_DUMP_BYTES} bytes"));
    }
    let body = text.strip_suffix('\n').unwrap_or(text);
    let mut reader = Reader {
        header: Header::default(),
        groups: Vec::new(),
        pending: None,
        type_lines: 0,
        end: None,
    };
    let mut line_count = 0;
    for (index, raw) in body.split('\n').enumerate() {
        line_count = index + 1;
        // A client on Windows ends its lines with CR LF.
        let raw = raw.strip_suffix('\r').unwrap_or(raw);
        let fields: Vec<&str> = raw.split('\t').collect();
        if index == 0 {
            if fields != ["OXABL-REFLECT", "1"] {
                return fail(1, "the dump does not start with `OXABL-REFLECT\\t1`");
            }
            continue;
        }
        if reader.end.is_some() {
            return fail(line_count, "text after the END line");
        }
        reader.line(line_count, &fields)?;
    }
    reader.finish(line_count + 1)
}

impl Reader {
    fn line(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        match fields[0] {
            "OPENEDGE" | "PROVERSION" | "PROPATH" => self.header_line(line, fields),
            "REQUEST" => self.request(line, fields),
            "NOTLOADED" => self.not_loaded(line, fields),
            "TYPE" => self.type_line(line, fields),
            "END" => self.end_line(line, fields),
            "IMPLEMENTS" | "ENUM" | "CONSTRUCTOR" | "METHOD" | "PROPERTY" | "EVENT"
            | "VARIABLE" | "HIDDEN" => self.member_line(line, fields),
            other => fail(line, format!("`{other}` is not a line of the dump")),
        }
    }

    fn header_line(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        if !self.groups.is_empty() || self.pending.is_some() {
            return fail(line, format!("`{}` after the first REQUEST", fields[0]));
        }
        expect_count(line, fields, 2)?;
        let value = non_empty(line, fields[1], fields[0])?;
        let already = match fields[0] {
            "OPENEDGE" => replace(&mut self.header.openedge, release_of(line, value)?),
            "PROVERSION" => replace(&mut self.header.proversion, value.to_string()),
            _ => std::mem::replace(&mut self.header.propath, true),
        };
        if already {
            return fail(line, format!("a second `{}` line", fields[0]));
        }
        Ok(())
    }

    fn request(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        expect_count(line, fields, 3)?;
        self.close_pending()?;
        let form = match fields[2] {
            "plain" => Form::Plain,
            "bare" => Form::Bare,
            "closed-a" => Form::ClosedA,
            "closed-b" => Form::ClosedB,
            "closure" => Form::Closure,
            other => return fail(line, format!("`{other}` is not a REQUEST form")),
        };
        let requested = non_empty(line, fields[1], "REQUEST name")?.to_string();
        self.pending = Some(Pending {
            line,
            requested,
            form,
            outcome: None,
        });
        Ok(())
    }

    fn not_loaded(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        expect_count(line, fields, 3)?;
        let name = non_empty(line, fields[1], "NOTLOADED name")?;
        let number: u32 = fields[2]
            .parse()
            .or_else(|_| fail(line, format!("`{}` is not a message number", fields[2])))?;
        let pending = self.open_request(line, "NOTLOADED")?;
        if fold(base_of(&pending.requested)) != fold(name) {
            return fail(
                line,
                format!(
                    "NOTLOADED names `{name}`, REQUEST asked for `{}`",
                    pending.requested
                ),
            );
        }
        pending.outcome = Some(Located {
            line,
            value: Outcome::NotLoaded(number),
        });
        Ok(())
    }

    fn type_line(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        expect_count(line, fields, 5)?;
        self.type_lines += 1;
        let reflected = parse_type(line, fields)?;
        let pending = self.open_request(line, "TYPE")?;
        pending.outcome = Some(Located {
            line,
            value: Outcome::Loaded(Box::new(reflected)),
        });
        Ok(())
    }

    fn member_line(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        let word = fields[0];
        let Some(Located {
            value: Outcome::Loaded(reflected),
            ..
        }) = self.pending.as_mut().and_then(|p| p.outcome.as_mut())
        else {
            return fail(line, format!("`{word}` line outside of a TYPE"));
        };
        match word {
            "IMPLEMENTS" => {
                expect_count(line, fields, 2)?;
                let node = parse_node(line, fields[1])?;
                reflected.implements.push(Located { line, value: node });
            }
            "ENUM" => {
                expect_count(line, fields, 3)?;
                if reflected.kind != TypeKind::Enum {
                    return fail(line, "ENUM line in a type that is not an enum");
                }
                let name = non_empty(line, fields[1], "ENUM name")?.to_string();
                let value = fields[2]
                    .parse()
                    .or_else(|_| fail(line, format!("`{}` is not an integer", fields[2])))?;
                reflected.enum_values.push((name, value));
            }
            "HIDDEN" => {
                expect_count(line, fields, 4)?;
                let hidden = parse_hidden(line, fields)?;
                reflected.hidden.push(Located {
                    line,
                    value: hidden,
                });
            }
            _ => {
                let member = parse_member(line, fields)?;
                reflected.members.push(Located {
                    line,
                    value: member,
                });
            }
        }
        Ok(())
    }

    fn end_line(&mut self, line: usize, fields: &[&str]) -> Result<(), String> {
        expect_count(line, fields, 2)?;
        let count: usize = fields[1]
            .parse()
            .or_else(|_| fail(line, format!("`{}` is not a count", fields[1])))?;
        self.close_pending()?;
        if count != self.type_lines {
            return fail(
                line,
                format!(
                    "END says {count} types, the dump has {} TYPE lines",
                    self.type_lines
                ),
            );
        }
        self.end = Some(line);
        Ok(())
    }

    fn finish(mut self, next_line: usize) -> Result<Dump, String> {
        if self.end.is_none() {
            return fail(next_line, "the dump has no END line");
        }
        self.close_pending()?;
        let openedge = self.header.openedge.take();
        let proversion = self.header.proversion.take();
        match (openedge, proversion) {
            (Some(openedge), Some(proversion)) => Ok(Dump {
                openedge,
                proversion,
                groups: self.groups,
            }),
            (None, _) => fail(1, "the dump has no OPENEDGE line"),
            (_, None) => fail(1, "the dump has no PROVERSION line"),
        }
    }

    fn open_request(&mut self, line: usize, word: &str) -> Result<&mut Pending, String> {
        match self.pending.as_mut() {
            Some(pending) if pending.outcome.is_none() => Ok(pending),
            Some(_) => fail(line, format!("a second result (`{word}`) for one REQUEST")),
            None => fail(line, format!("`{word}` with no REQUEST before it")),
        }
    }

    fn close_pending(&mut self) -> Result<(), String> {
        let Some(pending) = self.pending.take() else {
            return Ok(());
        };
        let Some(outcome) = pending.outcome else {
            return fail(pending.line, "REQUEST has no TYPE or NOTLOADED");
        };
        self.groups.push(Group {
            line: pending.line,
            requested: pending.requested,
            form: pending.form,
            outcome,
        });
        Ok(())
    }
}

/// Put `value` in `slot`; say whether the slot was full.
fn replace(slot: &mut Option<String>, value: String) -> bool {
    slot.replace(value).is_some()
}

/// The release in the text of `$DLC/version`: `OpenEdge Release 12.8.9 as of ...`.
fn release_of(line: usize, text: &str) -> Result<String, String> {
    let after = text.split_once("Release ").map(|(_, after)| after);
    match after.and_then(|after| after.split_whitespace().next()) {
        Some(release) => Ok(release.to_string()),
        None => fail(line, "OPENEDGE has no `Release <number>`"),
    }
}

/// The name of a request without the documented type parameters.
pub fn base_of(requested: &str) -> &str {
    requested.split('<').next().unwrap_or(requested)
}

fn expect_count(line: usize, fields: &[&str], count: usize) -> Result<(), String> {
    if fields.len() == count {
        return Ok(());
    }
    fail(
        line,
        format!(
            "`{}` takes {} fields, the line has {}",
            fields[0],
            count,
            fields.len()
        ),
    )
}

fn non_empty<'a>(line: usize, text: &'a str, what: &str) -> Result<&'a str, String> {
    if text.is_empty() {
        return fail(line, format!("{what} is empty"));
    }
    Ok(text)
}

fn parse_type(line: usize, fields: &[&str]) -> Result<Reflected, String> {
    let Node::Class { name, args } = parse_node(line, fields[1])? else {
        unreachable!("the reader makes no type parameter");
    };
    let kind = match fields[2] {
        "class" => TypeKind::Class,
        "interface" => TypeKind::Interface,
        "enum" => TypeKind::Enum,
        other => return fail(line, format!("`{other}` is not a type kind")),
    };
    let set = flag_set(line, fields[3], TYPE_FLAGS)?;
    let has = |flag: &str| set.contains(&flag);
    if has("flagsenum") && kind != TypeKind::Enum {
        return fail(line, "the flag `flagsenum` on a type that is not an enum");
    }
    let super_class = match fields[4] {
        "-" => None,
        text => Some(Located {
            line,
            value: parse_node(line, text)?,
        }),
    };
    Ok(Reflected {
        line,
        name,
        name_args: args,
        kind,
        flags: TypeFlags {
            is_abstract: has("abstract"),
            is_final: has("final"),
            flags_enum: has("flagsenum"),
            generic: has("generic"),
        },
        super_class,
        implements: Vec::new(),
        enum_values: Vec::new(),
        members: Vec::new(),
        hidden: Vec::new(),
    })
}

fn parse_hidden(line: usize, fields: &[&str]) -> Result<Hidden, String> {
    let kind = MemberKind::parse(line, fields[1])?;
    let name = non_empty(line, fields[2], "HIDDEN name")?.to_string();
    let access = Access::parse(line, fields[3])?;
    if matches!(access, Access::Public | Access::Protected) {
        return fail(line, "HIDDEN takes a private or package member only");
    }
    Ok(Hidden { kind, name, access })
}

fn parse_member(line: usize, fields: &[&str]) -> Result<Member, String> {
    let (kind, count) = match fields[0] {
        "CONSTRUCTOR" => (MemberKind::Constructor, 3),
        "METHOD" => (MemberKind::Method, 6),
        "PROPERTY" => (MemberKind::Property, 7),
        "EVENT" => (MemberKind::Event, 5),
        _ => (MemberKind::Variable, 5),
    };
    expect_count(line, fields, count)?;
    // A constructor line has no name or flags.
    let mut member = Member {
        kind,
        name: String::new(),
        access: Access::Public,
        flags: no_flags(),
        ty: None,
        params: Vec::new(),
        getter: None,
        setter: None,
    };
    let rest = if kind == MemberKind::Constructor {
        member.access = parse_member_access(line, fields[1])?;
        &fields[2..]
    } else {
        member.name = non_empty(line, fields[1], "the member name")?.to_string();
        member.access = parse_member_access(line, fields[2])?;
        member.flags = parse_flags(line, fields[3])?;
        &fields[4..]
    };
    match kind {
        MemberKind::Constructor | MemberKind::Event => member.params = parse_params(line, rest[0])?,
        MemberKind::Method => {
            member.ty = Some(parse_ty(line, rest[0])?);
            member.params = parse_params(line, rest[1])?;
        }
        MemberKind::Property => {
            member.ty = Some(parse_ty(line, rest[0])?);
            member.getter = parse_accessor(line, rest[1])?;
            member.setter = parse_accessor(line, rest[2])?;
        }
        MemberKind::Variable => member.ty = Some(parse_ty(line, rest[0])?),
    }
    Ok(member)
}

fn no_flags() -> Flags {
    Flags {
        is_static: false,
        is_abstract: false,
        is_final: false,
        is_override: false,
    }
}

/// The access of a listed member: the private and package members come in `HIDDEN` lines.
fn parse_member_access(line: usize, text: &str) -> Result<Access, String> {
    match Access::parse(line, text)? {
        access @ (Access::Public | Access::Protected) => Ok(access),
        _ => fail(line, format!("a {text} member goes in a HIDDEN line")),
    }
}

fn parse_accessor(line: usize, text: &str) -> Result<Option<Access>, String> {
    match text {
        "-" => Ok(None),
        text => Access::parse(line, text).map(Some),
    }
}

fn parse_flags(line: usize, text: &str) -> Result<Flags, String> {
    let set = flag_set(line, text, MEMBER_FLAGS)?;
    Ok(Flags {
        is_static: set.contains(&"static"),
        is_abstract: set.contains(&"abstract"),
        is_final: set.contains(&"final"),
        is_override: set.contains(&"override"),
    })
}

/// A comma list of flags, `-` for none. An unknown or repeated flag fails.
fn flag_set<'a>(line: usize, text: &'a str, allowed: &[&str]) -> Result<Vec<&'a str>, String> {
    if text == "-" {
        return Ok(Vec::new());
    }
    let mut set: Vec<&str> = Vec::new();
    for flag in text.split(',') {
        if !allowed.contains(&flag) {
            return fail(line, format!("`{flag}` is not a flag here"));
        }
        if set.contains(&flag) {
            return fail(line, format!("the flag `{flag}` twice"));
        }
        set.push(flag);
    }
    Ok(set)
}

fn parse_params(line: usize, text: &str) -> Result<Vec<Param>, String> {
    if text == "-" {
        return Ok(Vec::new());
    }
    text.split(';')
        .map(|param| parse_param(line, param))
        .collect()
}

/// `<Mode>:<Name>:<DataType>:<DataTypeName or ->:<Extent>`.
fn parse_param(line: usize, text: &str) -> Result<Param, String> {
    let parts: Vec<&str> = text.split(':').collect();
    if parts.len() != 5 {
        return fail(
            line,
            format!("`{text}` is not `Mode:Name:DataType:TypeName:Extent`"),
        );
    }
    let name = non_empty(line, parts[1], "a parameter name")?.to_string();
    let ty = parse_ty_parts(line, &parts[2..])?;
    let mode = parse_mode(line, parts[0], ty.data)?;
    Ok(Param { mode, name, ty })
}

/// The names of a `Progress.Reflect.ParameterMode` value, joined with commas.
/// No mode is only for a `BUFFER` parameter.
fn parse_mode(line: usize, text: &str, data: Data) -> Result<Mode, String> {
    let mut direction = "";
    let (mut append, mut bind, mut by_reference) = (false, false, false);
    let names: Vec<&str> = if text.is_empty() {
        Vec::new()
    } else {
        text.split(',').collect()
    };
    for (index, name) in names.iter().enumerate() {
        if names[..index].contains(name) {
            return fail(line, format!("the mode `{name}` twice"));
        }
        match *name {
            "Input" => direction = pick_direction(line, direction, "input")?,
            "Output" => direction = pick_direction(line, direction, "output")?,
            "InputOutput" => direction = pick_direction(line, direction, "input-output")?,
            "Append" => append = true,
            "Bind" => bind = true,
            "ByReference" => by_reference = true,
            other => return fail(line, format!("`{other}` is not a parameter mode")),
        }
    }
    if direction.is_empty() {
        if data != Data::Word("BUFFER") {
            return fail(line, "a parameter with no mode must be a BUFFER");
        }
        direction = "buffer";
    }
    Ok(Mode {
        direction,
        append,
        bind,
        by_reference,
    })
}

fn pick_direction(
    line: usize,
    current: &'static str,
    next: &'static str,
) -> Result<&'static str, String> {
    if current.is_empty() {
        return Ok(next);
    }
    fail(line, format!("the modes `{current}` and `{next}` together"))
}

/// `<DataType>:<DataTypeName or ->:<Extent>`.
fn parse_ty(line: usize, text: &str) -> Result<Ty, String> {
    let parts: Vec<&str> = text.split(':').collect();
    if parts.len() != 3 {
        return fail(line, format!("`{text}` is not `DataType:TypeName:Extent`"));
    }
    parse_ty_parts(line, &parts)
}

fn parse_ty_parts(line: usize, parts: &[&str]) -> Result<Ty, String> {
    assert_eq!(parts.len(), 3);
    let extent = match parts[2] {
        "?" => Extent::Indeterminate,
        "0" => Extent::Scalar,
        digits => match digits.parse::<u32>() {
            Ok(size) if size > 0 && digits.bytes().all(|b| b.is_ascii_digit()) => {
                Extent::Fixed(size)
            }
            _ => return fail(line, format!("`{digits}` is not an extent")),
        },
    };
    if parts[0].eq_ignore_ascii_case("Object") {
        if parts[1] == "-" {
            return fail(line, "an Object type needs its class name");
        }
        let class = parse_node(line, parts[1])?;
        return Ok(Ty {
            data: Data::Object,
            class: Some(class),
            extent,
        });
    }
    let word = DATA_TYPES
        .iter()
        .find(|(name, _)| name.eq_ignore_ascii_case(parts[0]))
        .map(|(_, word)| *word);
    let Some(word) = word else {
        return fail(line, format!("`{}` is not a data type", parts[0]));
    };
    if parts[1] != "-" {
        return fail(
            line,
            format!("the data type `{}` has no class name", parts[0]),
        );
    }
    Ok(Ty {
        data: Data::Word(word),
        class: None,
        extent,
    })
}

/// A class name with optional type arguments: `A.B<C.D,E<F>>`.
pub fn parse_node(line: usize, text: &str) -> Result<Node, String> {
    let (node, rest) = parse_node_at(line, text, 0)?;
    if !rest.is_empty() {
        return fail(line, format!("`{rest}` after the class name in `{text}`"));
    }
    Ok(node)
}

fn parse_node_at(line: usize, text: &str, depth: usize) -> Result<(Node, &str), String> {
    if depth > MAX_NESTING {
        return fail(
            line,
            format!("class names nested deeper than {MAX_NESTING}: `{text}`"),
        );
    }
    let end = text.find(['<', ',', '>']).unwrap_or(text.len());
    let name = &text[..end];
    let bad = |c: char| c.is_whitespace() || c.is_control() || ":;\"|".contains(c);
    if name.is_empty() || name.contains(bad) {
        return fail(line, format!("`{text}` does not start with a class name"));
    }
    let mut rest = &text[end..];
    let mut args = Vec::new();
    if let Some(after) = rest.strip_prefix('<') {
        rest = after;
        loop {
            if args.len() == MAX_ARGS {
                return fail(
                    line,
                    format!("more than {MAX_ARGS} type arguments in `{text}`"),
                );
            }
            let (arg, after_arg) = parse_node_at(line, rest, depth + 1)?;
            args.push(arg);
            if let Some(more) = after_arg.strip_prefix(',') {
                rest = more;
            } else if let Some(done) = after_arg.strip_prefix('>') {
                rest = done;
                break;
            } else {
                return fail(line, format!("the type arguments in `{text}` do not end"));
            }
        }
    }
    let name = name.to_string();
    Ok((Node::Class { name, args }, rest))
}
