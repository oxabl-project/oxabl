//! The hover of a built-in type and of a built-in member. A built-in type has no source file,
//! so the text comes from the rows of the shipped catalog (`docs/design/builtin-classes.md`,
//! "Hover and go to definition"). The signature of a member is `MemberView::write_signature`,
//! and the link is the page of the declaring type.

use oxabl_semantic::builtin::{
    BuiltinMemberId, BuiltinMemberKind, BuiltinTypeId, Catalog, MemberView, TypeView,
};
use oxabl_semantic::{ClassKind, SymbolId, SymbolTable};

use crate::navigate::class_page_url;
use crate::schema_hover::{code, inline};

/// At most this many signatures in one hover.
const MAX_SIGNATURES: usize = 10;

/// The note of a row that only the documentation lists.
const DOCS_ONLY_NOTE: &str = "From the documentation only: oxabl has no runtime signature for it.";

fn kind_word(ty: &TypeView<'_>) -> &'static str {
    match ty.kind() {
        ClassKind::Class => "class",
        ClassKind::Interface => "interface",
        ClassKind::Enum => "enum",
    }
}

/// The version of OpenEdge that the catalog describes: `12.8`.
fn push_version(out: &mut String) {
    let (major, minor) = Catalog::shipped().version();
    out.push_str(&major.to_string());
    out.push('.');
    out.push_str(&minor.to_string());
}

/// `. [Progress documentation](<page of `ty`>)`.
fn push_link(out: &mut String, ty: &TypeView<'_>) {
    out.push_str(". [Progress documentation](");
    out.push_str(&class_page_url(ty));
    out.push(')');
}

/// ` (OpenEdge 12.8). [Progress documentation](<page of `ty`>)`.
fn push_version_and_link(out: &mut String, ty: &TypeView<'_>) {
    out.push_str(" (OpenEdge ");
    push_version(out);
    out.push(')');
    push_link(out, ty);
}

/// `, ` between the names of `types`.
fn push_names(out: &mut String, types: impl Iterator<Item = BuiltinTypeId>) {
    let catalog = Catalog::shipped();
    for (position, id) in types.enumerate() {
        if position > 0 {
            out.push_str(", ");
        }
        out.push_str(catalog.ty(id).name());
    }
}

/// The header of a type as ABL declares it: the documented name with its type parameters,
/// the supertypes and the `FINAL` or `ABSTRACT` word.
fn header(ty: &TypeView<'_>) -> String {
    let mut out = String::from(match ty.kind() {
        ClassKind::Class => "CLASS ",
        ClassKind::Interface => "INTERFACE ",
        ClassKind::Enum => "ENUM ",
    });
    out.push_str(ty.name());
    if ty.is_generic() {
        out.push('<');
        for (position, param) in ty.type_params().enumerate() {
            if position > 0 {
                out.push_str(", ");
            }
            out.push_str(param);
        }
        out.push('>');
    }
    let interfaces = ty.interfaces();
    match ty.kind() {
        ClassKind::Class => {
            if let Some(parent) = ty.parent() {
                out.push_str(" INHERITS ");
                push_names(&mut out, std::iter::once(parent));
            }
            if interfaces.len() > 0 {
                out.push_str(" IMPLEMENTS ");
                push_names(&mut out, interfaces);
            }
            if ty.is_final() {
                out.push_str(" FINAL");
            }
            if ty.is_abstract() {
                out.push_str(" ABSTRACT");
            }
        }
        ClassKind::Interface => {
            if interfaces.len() > 0 {
                out.push_str(" INHERITS ");
                push_names(&mut out, interfaces);
            }
        }
        ClassKind::Enum => {}
    }
    out
}

/// The hover of the built-in type `id`.
pub(super) fn type_hover(id: BuiltinTypeId) -> String {
    let ty = Catalog::shipped().ty(id);
    let mut out = code(&header(&ty));
    out.push_str("\n\nBuilt-in ");
    out.push_str(kind_word(&ty));
    out.push_str(" of OpenEdge ");
    push_version(&mut out);
    push_link(&mut out, &ty);
    out
}

/// Whether the rows `a` and `b` take the same parameters, with the same modes.
fn same_parameters(a: &MemberView<'_>, b: &MemberView<'_>) -> bool {
    let (mut a, mut b) = (a.params(), b.params());
    a.len() == b.len() && a.all(|x| b.next().is_some_and(|y| x.mode == y.mode && x.ty == y.ty))
}

/// The rows that the hover of the member symbol `sym` shows, nearest level first: for a method,
/// the overload set that the pick reads, and otherwise the row of the symbol. A method that a
/// type declares again with the parameters of a nearer one (a class and the interface it
/// implements both list it) is shown once, at the nearer level.
fn rows_of(symbols: &SymbolTable, sym: SymbolId, row: BuiltinMemberId) -> Vec<BuiltinMemberId> {
    let catalog = Catalog::shipped();
    if catalog.member(row).kind() == BuiltinMemberKind::Method
        && let Some(overloads) = symbols.method_overloads(sym)
    {
        let mut rows: Vec<BuiltinMemberId> = Vec::with_capacity(overloads.len());
        for id in overloads
            .iter()
            .filter_map(|&candidate| symbols.builtin_member(candidate))
        {
            let member = catalog.member(id);
            let again = rows.iter().any(|&kept| {
                let kept = catalog.member(kept);
                kept.is_static() == member.is_static() && same_parameters(&kept, &member)
            });
            if !again {
                rows.push(id);
            }
        }
        if !rows.is_empty() {
            return rows;
        }
    }
    vec![row]
}

/// The last paragraph of a group of rows that one type declares.
fn push_declared(out: &mut String, owner: &TypeView<'_>, docs_only: bool) {
    if docs_only {
        out.push_str("\n\n");
        out.push_str(DOCS_ONLY_NOTE);
    }
    out.push_str("\n\nDeclared in built-in ");
    out.push_str(kind_word(owner));
    out.push(' ');
    out.push_str(&inline(owner.name()));
    push_version_and_link(out, owner);
}

/// The hover of the built-in member that the symbol `sym` stands for with the row `row`: each
/// declaration of its overload set as a code block (at most 10), then one line for each
/// declaring type.
pub(super) fn member_hover(symbols: &SymbolTable, sym: SymbolId, row: BuiltinMemberId) -> String {
    let catalog = Catalog::shipped();
    let first = catalog.member(row);
    let owner = catalog.ty(first.owner());
    if first.kind() == BuiltinMemberKind::EnumValue {
        let mut name = String::from(owner.name());
        name.push(':');
        name.push_str(first.name());
        let mut out = code(&name);
        out.push_str("\n\nMember of built-in enum ");
        out.push_str(&inline(owner.name()));
        push_version_and_link(&mut out, &owner);
        return out;
    }
    let rows = rows_of(symbols, sym, row);
    let mut out = String::new();
    let mut group: Option<(TypeView<'_>, bool)> = None;
    for (shown, &id) in rows.iter().enumerate() {
        if shown == MAX_SIGNATURES {
            out.push_str("\n\n");
            out.push_str(&(rows.len() - shown).to_string());
            out.push_str(" more overloads.");
            break;
        }
        let member = catalog.member(id);
        let owner = catalog.ty(member.owner());
        if let Some((previous, docs_only)) = group
            && previous.id() != owner.id()
        {
            push_declared(&mut out, &previous, docs_only);
            group = None;
        }
        let docs_only = group.is_some_and(|(_, docs_only)| docs_only) || member.is_docs_only();
        group = Some((owner, docs_only));
        let mut text = String::new();
        member.write_signature(&mut text);
        if !out.is_empty() {
            out.push_str("\n\n");
        }
        out.push_str(&code(&text));
    }
    if let Some((owner, docs_only)) = group {
        push_declared(&mut out, &owner, docs_only);
    }
    out
}
