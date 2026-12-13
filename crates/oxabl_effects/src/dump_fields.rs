//! A stable text rendering of the fields of a [`FileEffects`], for snapshots:
//! the field uses, the record uses, the table names, and the fields of each
//! effect.

use oxabl_ast::Span;

use crate::FileEffects;
use crate::dump::{line_of, table};
use crate::model::{Effect, EffectUnknown, FieldAccess, FieldList, Join};

fn names(list: &[String]) -> String {
    list.join(",")
}

fn field_list(l: &FieldList) -> String {
    match l {
        FieldList::All => "all".to_string(),
        FieldList::Except(n) => format!("except({})", names(n)),
        FieldList::Only(n) => format!("only({})", names(n)),
    }
}

fn join(out: &mut String, j: &Join) {
    out.push_str(&format!(
        " join({} {} {}.{} {}{})",
        j.field,
        j.op.as_str(),
        j.other_buffer,
        j.other_field,
        j.kind.as_str(),
        if j.conjunct { "" } else { " or" }
    ));
}

fn written_at(source: &str, at: Span) -> &str {
    source.get(at.start as usize..at.end as usize).unwrap_or("")
}

/// The field uses, record uses, table names and the fields of each effect,
/// one line each, in source order.
pub(crate) fn dump_fields(fe: &FileEffects, source: &str) -> String {
    let mut out = String::new();
    for u in fe.field_uses() {
        let access = match u.access {
            FieldAccess::Read => "read".to_string(),
            FieldAccess::Write(k) => format!("write({})", k.as_str()),
        };
        out.push_str(&format!(
            "field @{} {} {}.{}",
            line_of(source, u.at.start),
            access,
            table(&u.table),
            u.field
        ));
        if u.abbreviated {
            out.push_str(&format!(" abbreviated({})", written_at(source, u.at)));
        }
        out.push('\n');
    }
    for r in fe.record_uses() {
        out.push_str(&format!(
            "record @{} {} {} {}\n",
            line_of(source, r.at.start),
            r.kind.as_str(),
            table(&r.table),
            field_list(&r.fields)
        ));
    }
    for t in fe.table_name_uses() {
        out.push_str(&format!(
            "table @{} {}",
            line_of(source, t.at.start),
            t.table
        ));
        if t.abbreviated {
            out.push_str(&format!(" abbreviated({})", written_at(source, t.at)));
        }
        out.push('\n');
    }
    for e in fe.effects() {
        effect_fields(&mut out, source, e);
    }
    for u in fe.units() {
        for (r, at) in u
            .unknown
            .iter()
            .filter(|(r, _)| *r == EffectUnknown::DynamicField)
        {
            out.push_str(&format!(
                "unknown {} @{}\n",
                r.as_str(),
                line_of(source, at.start)
            ));
        }
    }
    out
}

fn effect_fields(out: &mut String, source: &str, e: &Effect) {
    let f = &e.fields;
    if f.read.is_empty()
        && f.written.is_empty()
        && !f.all_read
        && !f.all_written
        && e.joins.is_empty()
    {
        return;
    }
    out.push_str(&format!(
        "effect @{} {} {}",
        line_of(source, e.at.start),
        e.op.as_str(),
        table(&e.table)
    ));
    if !f.read.is_empty() {
        out.push_str(&format!(" read[{}]", names(&f.read)));
    }
    if !f.written.is_empty() {
        out.push_str(&format!(" written[{}]", names(&f.written)));
    }
    if f.all_read {
        out.push_str(" all-read");
    }
    if f.all_written {
        out.push_str(" all-written");
    }
    if !f.except.is_empty() {
        out.push_str(&format!(" except[{}]", names(&f.except)));
    }
    for j in &e.joins {
        join(out, j);
    }
    out.push('\n');
}
