//! The application of one `UPDATE`, `RENAME` or `DROP` directive to the schema
//! that the directives and records before it made.
//!
//! A change that cannot apply (an object the schema does not have, a rename
//! onto a name that is taken, a drop of a field that the primary index uses)
//! changes nothing and gives the warning `SCHEMA0020` at the directive.

use oxabl_common::FileSpan;
use oxabl_lexer::oxabl_atom::OxablAtom;

use super::Fold;
use crate::atom::fold_atom;
use crate::patch::{Change, ChangeAction, ChangeTarget, Patch, index_bits};
use crate::schema::{Schema, Table};

/// Apply `change` to `schema`.
pub(super) fn apply_change(fold: &mut Fold<'_>, schema: &mut Schema, change: Change) {
    let Change {
        action,
        target,
        source,
    } = change;
    let keyword = action.keyword();
    let what = target.describe();
    let result = match &target {
        ChangeTarget::Table { name, .. } => apply_to_table(fold, schema, name, action, source),
        ChangeTarget::Field {
            table,
            table_display,
            name,
            ..
        } => with_table(schema, table, table_display, |t| {
            apply_to_field(t, name, action)
        })
        .map(|()| fold.touch(table, source, false)),
        ChangeTarget::Index {
            table,
            table_display,
            name,
            ..
        } => with_table(schema, table, table_display, |t| {
            apply_to_index(t, name, action)
        })
        .map(|()| fold.touch(table, source, false)),
        ChangeTarget::Sequence { name, .. } => apply_to_sequence(schema, name, action),
    };
    if let Err(why) = result {
        fold.unapplied(keyword, source, &what, &why);
    }
}

type Applied = Result<(), String>;

/// Run `apply` on the table `table` of `schema`.
fn with_table(
    schema: &mut Schema,
    table: &OxablAtom,
    table_display: &str,
    apply: impl FnOnce(&mut Table) -> Applied,
) -> Applied {
    let id = schema
        .own_table_id(table)
        .ok_or_else(|| format!("no table `{table_display}`"))?;
    apply(schema.table_mut(id))
}

fn apply_to_table(
    fold: &mut Fold<'_>,
    schema: &mut Schema,
    name: &OxablAtom,
    action: ChangeAction,
    source: FileSpan,
) -> Applied {
    let id = schema
        .own_table_id(name)
        .ok_or_else(|| "no such table".to_string())?;
    match action {
        ChangeAction::Update(Patch::Table(patch)) => {
            patch.apply_to(schema.table_mut(id));
            fold.touch(name, source, false);
        }
        ChangeAction::Rename { to } => {
            let renamed = fold_atom(&to);
            if schema
                .own_table_id(&renamed)
                .is_some_and(|other| other != id)
            {
                return Err(format!("table `{to}` exists"));
            }
            // The dump name of a table that has none is the name it had when it
            // was loaded, and a rename keeps it (OpenEdge does: step RN02).
            let table = schema.table_mut(id);
            if table.dump_name.is_none() {
                table.dump_name = Some(table.display_name.clone());
            }
            schema.rename_table(id, &to);
            fold.touch_rename(name, &renamed, source);
        }
        ChangeAction::Drop => schema.remove_table(id),
        ChangeAction::Update(_) => return Err("the update is not for a table".to_string()),
    }
    Ok(())
}

fn apply_to_field(table: &mut Table, name: &OxablAtom, action: ChangeAction) -> Applied {
    let at = table
        .fields
        .iter()
        .position(|f| f.name == *name)
        .ok_or_else(|| "no such field".to_string())?;
    match action {
        ChangeAction::Update(Patch::Field(patch)) => patch.apply_to(&mut table.fields[at]),
        ChangeAction::Rename { to } => {
            let renamed = fold_atom(&to);
            if table
                .fields
                .iter()
                .enumerate()
                .any(|(i, f)| i != at && f.name == renamed)
            {
                return Err(format!("field `{to}` exists"));
            }
            for index in &mut table.indexes {
                for part in index.fields.iter_mut().filter(|part| part.name == *name) {
                    part.name = renamed.clone();
                    part.display_name.clone_from(&to);
                }
            }
            let field = &mut table.fields[at];
            field.name = renamed;
            field.display_name = to;
        }
        ChangeAction::Drop => {
            // OpenEdge drops each index that uses the field, and refuses the
            // drop when the primary index is one of them (step DL02).
            let uses =
                |index: &crate::schema::Index| index.fields.iter().any(|part| part.name == *name);
            if let Some(index) = table.indexes.iter().find(|i| i.primary && uses(i)) {
                return Err(format!(
                    "the primary index `{}` uses it; make another index primary first",
                    index.display_name
                ));
            }
            table.indexes.retain(|index| !uses(index));
            table.fields.remove(at);
        }
        ChangeAction::Update(_) => return Err("the update is not for a field".to_string()),
    }
    Ok(())
}

fn apply_to_index(table: &mut Table, name: &OxablAtom, action: ChangeAction) -> Applied {
    let at = table
        .indexes
        .iter()
        .position(|i| i.name == *name)
        .ok_or_else(|| "no such index".to_string())?;
    match action {
        ChangeAction::Update(Patch::Index(patch)) => {
            patch.apply_to(&mut table.indexes[at]);
            // A table has one primary index.
            if patch.set.contains(index_bits::PRIMARY) && patch.index.primary {
                for (i, index) in table.indexes.iter_mut().enumerate() {
                    index.primary = i == at;
                }
            }
        }
        ChangeAction::Rename { to } => {
            let renamed = fold_atom(&to);
            if table
                .indexes
                .iter()
                .enumerate()
                .any(|(i, index)| i != at && index.name == renamed)
            {
                return Err(format!("index `{to}` exists"));
            }
            let index = &mut table.indexes[at];
            index.name = renamed;
            index.display_name = to;
        }
        ChangeAction::Drop => table.drop_index(at).map_err(String::from)?,
        ChangeAction::Update(_) => return Err("the update is not for an index".to_string()),
    }
    Ok(())
}

fn apply_to_sequence(schema: &mut Schema, name: &OxablAtom, action: ChangeAction) -> Applied {
    if schema.get_sequence(name).is_none() {
        return Err("no such sequence".to_string());
    }
    match action {
        ChangeAction::Update(Patch::Sequence(patch)) => {
            if let Some(sequence) = schema.sequence_mut(name) {
                patch.apply_to(sequence);
            }
        }
        ChangeAction::Rename { to } => {
            if schema
                .get_sequence(&fold_atom(&to))
                .is_some_and(|other| other.name != *name)
            {
                return Err(format!("sequence `{to}` exists"));
            }
            schema.rename_sequence(name, &to);
        }
        ChangeAction::Drop => schema.remove_sequence(name),
        ChangeAction::Update(_) => return Err("the update is not for a sequence".to_string()),
    }
    Ok(())
}
