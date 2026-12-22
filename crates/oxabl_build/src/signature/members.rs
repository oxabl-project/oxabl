//! The bodies of a class, from its tree.

use std::ops::Range;

use oxabl_ast::{StatementKind, StmtList};
use oxabl_lexer::Kind;
use oxabl_parser::Program;
use oxabl_pipeline::ExpandedUnit;

use super::NoSignature;

/// The statements of each method, constructor, destructor and accessor of the
/// one class, interface or enum of `unit`, in text order and apart. An
/// interface and an enum have none.
pub(super) fn bodies(unit: &ExpandedUnit) -> Result<Vec<Range<u32>>, NoSignature> {
    let program = unit.program();
    let mut types = 0;
    let mut bodies = Vec::new();
    for statement in program.top_level() {
        match &statement.kind {
            StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
                types += 1;
                read(&mut bodies, program, *body)?;
            }
            StatementKind::Empty if is_enum(unit, statement.span.start, statement.span.end) => {
                types += 1;
            }
            StatementKind::Skipped { .. } => return Err(NoSignature::Unparsed),
            _ => {}
        }
    }
    if types != 1 {
        return Err(NoSignature::NotAClass);
    }
    Ok(bodies)
}

fn read(
    bodies: &mut Vec<Range<u32>>,
    program: &Program,
    members: StmtList,
) -> Result<(), NoSignature> {
    for statement in program.stmt_iter(members) {
        match &statement.kind {
            StatementKind::Skipped { .. } => return Err(NoSignature::Unparsed),
            StatementKind::Method { body, .. }
            | StatementKind::Constructor { body, .. }
            | StatementKind::Destructor { body } => add(bodies, program, *body)?,
            StatementKind::Property(property) => {
                for accessor in [property.get_body, property.set_body].into_iter().flatten() {
                    add(bodies, program, accessor)?;
                }
            }
            _ => {}
        }
    }
    Ok(())
}

/// The range from the first statement of `body` to its last one.
fn add(bodies: &mut Vec<Range<u32>>, program: &Program, body: StmtList) -> Result<(), NoSignature> {
    let mut statements = program.stmts(body).iter();
    let Some(first) = statements.next() else {
        return Ok(());
    };
    let last = statements.next_back().unwrap_or(first);
    let (first, last) = (
        program.pools.stmts.get(*first),
        program.pools.stmts.get(*last),
    );
    let range = first.span.start..last.span.end;
    let after = bodies.last().map_or(0, |body| body.end);
    if range.start < after || range.is_empty() {
        return Err(NoSignature::Unparsed);
    }
    bodies.push(range);
    Ok(())
}

fn is_enum(unit: &ExpandedUnit, start: u32, end: u32) -> bool {
    let tokens = unit.tokens();
    let first = tokens.partition_point(|token| token.start < start);
    tokens[first..]
        .iter()
        .take_while(|token| token.start < end)
        .any(|token| token.kind == Kind::KwEnum)
}
