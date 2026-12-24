//! A run of statements cut out of the pools of one parse and pasted into the
//! pools of another.
//!
//! A parser stores a node when it finishes it, so what a run of sibling
//! statements stores is one range of each pool. A paste appends the ranges and
//! adds one offset to each kind of handle, to the node ids and to the spans.
//! Names are interned again in the order the parse first asked for them, so the
//! pools after a paste are those that a parse of the same text makes.
//!
//! [`Shift`] lists every field of every node with no `..`: a new field does not
//! compile until it is listed here.

use std::collections::HashMap;

use rust_decimal::Decimal;

use crate::*;

/// The length of each pool at one point of a parse.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PoolMark {
    exprs: u32,
    expr_lists: u32,
    preproc_ifs: u32,
    type_args: u32,
    argument_modes: u32,
    stmts: u32,
    stmt_lists: u32,
    assigns: u32,
    run_args: u32,
    header_records: u32,
    join_records: u32,
    query_records: u32,
}

fn count(len: usize) -> u32 {
    u32::try_from(len).unwrap_or(u32::MAX)
}

fn part<T>(items: &[T], from: u32, to: u32) -> &[T] {
    &items[from as usize..to as usize]
}

impl PoolMark {
    pub fn of(exprs: &ExprPool, stmts: &StmtPool) -> PoolMark {
        PoolMark {
            exprs: count(exprs.nodes.len()),
            expr_lists: count(exprs.lists.len()),
            preproc_ifs: count(exprs.preproc_ifs.len()),
            type_args: count(exprs.type_args.len()),
            argument_modes: count(exprs.argument_modes.len()),
            stmts: count(stmts.nodes.len()),
            stmt_lists: count(stmts.lists.len()),
            assigns: count(stmts.assigns.len()),
            run_args: count(stmts.run_args.len()),
            header_records: count(stmts.header_records.len()),
            join_records: count(stmts.join_records.len()),
            query_records: count(stmts.query_records.len()),
        }
    }
}

/// One end of a run.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct RunMark {
    pub pools: PoolMark,
    /// The node ids allocated.
    pub node_ids: u32,
    /// The entries of the interner's log ([`NameInterner::log`]).
    pub names: usize,
}

/// The offsets of one shift. All are added with wrapping, so a shift to an
/// earlier place is the same operation. `CUT` says which of the two shifts it
/// is, so that each is compiled without the tests of the other.
struct By<'a, const CUT: bool> {
    byte: u32,
    node: u32,
    pools: PoolMark,
    names: Names<'a>,
    /// Cut only: the ends of the run, which every handle must lie between.
    bounds: (PoolMark, PoolMark),
    /// A handle or a name points outside what the run holds.
    odd: bool,
}

impl<const CUT: bool> By<'_, CUT> {
    #[inline]
    fn check(&mut self, index: usize, len: u32, pool: fn(PoolMark) -> u32) {
        if CUT {
            let (from, to) = self.bounds;
            let start = count(index);
            self.odd |= start < pool(from) || start.saturating_add(len) > pool(to);
        }
    }
}

/// What a shift does with a [`NameId`].
struct Names<'a> {
    /// Cut: the place of each name in the run's own names.
    local: Option<&'a HashMap<NameId, NameId>>,
    /// Paste: the name of each place in the new parse.
    interned: &'a [NameId],
}

/// The statements that one parse stored for a run of sibling statements.
#[derive(Debug)]
pub struct PoolRun {
    from: PoolMark,
    /// The first node id of the run.
    node: u32,
    node_count: u32,
    /// The byte where the run's text starts in the parse it was cut from.
    byte: u32,
    exprs: Box<[Expression]>,
    expr_lists: Box<[ExprId]>,
    preproc_ifs: Box<[PreprocIf<ExprId>]>,
    type_args: Box<[TypeArguments]>,
    argument_modes: Box<[(ExprId, ParameterDirection)]>,
    stmts: Box<[Statement]>,
    stmt_lists: Box<[StmtId]>,
    assigns: Box<[AssignPair]>,
    run_args: Box<[RunArgument]>,
    header_records: Box<[HeaderRecord]>,
    join_records: Box<[JoinRecord]>,
    query_records: Box<[QueryRecord]>,
    /// The sibling statements of the run.
    siblings: Box<[StmtId]>,
    /// The names of the run, one after the other, in the order the parse first
    /// asked for each.
    name_bytes: Box<str>,
    name_ends: Box<[u32]>,
}

/// Where a paste puts a run.
#[derive(Debug, Clone, Copy)]
pub struct Paste {
    /// The first node id of the pasted nodes.
    pub node_id: u32,
    /// The byte where the run's text starts in the new parse.
    pub byte: u32,
}

impl PoolRun {
    /// Cut what was stored between `from` and `to`. `siblings` are the
    /// statements of the run, and `byte` is where its text starts.
    pub fn cut(
        (exprs, stmts, names): (&ExprPool, &StmtPool, &NameInterner),
        (from, to): (RunMark, RunMark),
        siblings: &[StmtId],
        byte: u32,
    ) -> Option<PoolRun> {
        let (a, b) = (from.pools, to.pools);
        let mut local = HashMap::new();
        let mut name_bytes = String::new();
        let mut name_ends = Vec::new();
        for &id in &names.log()[from.names..to.names] {
            local.entry(id).or_insert_with(|| {
                name_bytes.push_str(names.get(id));
                name_ends.push(count(name_bytes.len()));
                NameId::from_index(name_ends.len() - 1)
            });
        }
        let mut run = PoolRun {
            from: a,
            node: from.node_ids + 1,
            node_count: to.node_ids - from.node_ids,
            byte,
            exprs: part(&exprs.nodes, a.exprs, b.exprs).into(),
            expr_lists: part(&exprs.lists, a.expr_lists, b.expr_lists).into(),
            preproc_ifs: part(&exprs.preproc_ifs, a.preproc_ifs, b.preproc_ifs).into(),
            type_args: part(&exprs.type_args, a.type_args, b.type_args).into(),
            argument_modes: part(&exprs.argument_modes, a.argument_modes, b.argument_modes).into(),
            stmts: part(&stmts.nodes, a.stmts, b.stmts).into(),
            stmt_lists: part(&stmts.lists, a.stmt_lists, b.stmt_lists).into(),
            assigns: part(&stmts.assigns, a.assigns, b.assigns).into(),
            run_args: part(&stmts.run_args, a.run_args, b.run_args).into(),
            header_records: part(&stmts.header_records, a.header_records, b.header_records).into(),
            join_records: part(&stmts.join_records, a.join_records, b.join_records).into(),
            query_records: part(&stmts.query_records, a.query_records, b.query_records).into(),
            siblings: siblings.into(),
            name_bytes: name_bytes.into(),
            name_ends: name_ends.into(),
        };
        let mut by = By::<true> {
            byte: 0,
            node: 0,
            pools: PoolMark::default(),
            names: Names {
                local: Some(&local),
                interned: &[],
            },
            bounds: (a, b),
            odd: false,
        };
        run.shift_all(&mut by);
        siblings.iter().for_each(|id| {
            let mut id = *id;
            id.shift(&mut by);
        });
        (!by.odd).then_some(run)
    }

    fn shift_all(&mut self, by: &mut By<'_, true>) {
        self.expr_lists.shift(by);
        self.argument_modes
            .iter_mut()
            .for_each(|(id, _)| id.shift(by));
        self.stmt_lists.shift(by);
        self.assigns.shift(by);
        self.run_args.shift(by);
        self.exprs.shift(by);
        self.preproc_ifs.shift(by);
        self.type_args.shift(by);
        self.stmts.shift(by);
        self.header_records.shift(by);
        self.join_records.shift(by);
        self.query_records.shift(by);
    }

    /// The node ids the run takes.
    pub fn node_ids(&self) -> u32 {
        self.node_count
    }

    /// The bytes the run keeps, about: the text that statements own themselves
    /// is taken as a share of their nodes.
    pub fn held_bytes(&self) -> usize {
        fn of<T>(items: &[T]) -> usize {
            std::mem::size_of_val(items)
        }
        of(&self.exprs)
            + of(&self.expr_lists)
            + of(&self.preproc_ifs)
            + of(&self.type_args)
            + of(&self.argument_modes)
            + of(&self.stmts)
            + self.stmts.len() * (std::mem::size_of::<Statement>() / 8)
            + of(&self.stmt_lists)
            + of(&self.assigns)
            + of(&self.run_args)
            + of(&self.header_records)
            + of(&self.join_records)
            + of(&self.query_records)
            + of(&self.siblings)
            + self.name_bytes.len()
            + of(&self.name_ends)
    }

    /// Append the run to the pools, and the ids of its sibling statements to
    /// `siblings`.
    pub fn paste(
        &self,
        (exprs, stmts, names): (&mut ExprPool, &mut StmtPool, &mut NameInterner),
        at: Paste,
        siblings: &mut Vec<StmtId>,
    ) {
        let to = PoolMark::of(exprs, stmts);
        let mut start = 0usize;
        let interned: Vec<NameId> = self
            .name_ends
            .iter()
            .map(|&end| {
                let text = &self.name_bytes[start..end as usize];
                start = end as usize;
                names.intern(text)
            })
            .collect();
        let from = self.from;
        let mut by = By::<false> {
            byte: at.byte.wrapping_sub(self.byte),
            node: at.node_id.wrapping_sub(self.node),
            pools: PoolMark {
                exprs: to.exprs.wrapping_sub(from.exprs),
                expr_lists: to.expr_lists.wrapping_sub(from.expr_lists),
                preproc_ifs: to.preproc_ifs.wrapping_sub(from.preproc_ifs),
                type_args: to.type_args.wrapping_sub(from.type_args),
                argument_modes: to.argument_modes.wrapping_sub(from.argument_modes),
                stmts: to.stmts.wrapping_sub(from.stmts),
                stmt_lists: to.stmt_lists.wrapping_sub(from.stmt_lists),
                assigns: to.assigns.wrapping_sub(from.assigns),
                run_args: to.run_args.wrapping_sub(from.run_args),
                header_records: to.header_records.wrapping_sub(from.header_records),
                join_records: to.join_records.wrapping_sub(from.join_records),
                query_records: to.query_records.wrapping_sub(from.query_records),
            },
            names: Names {
                local: None,
                interned: &interned,
            },
            bounds: (PoolMark::default(), PoolMark::default()),
            odd: false,
        };
        self.paste_exprs(exprs, &mut by);
        self.paste_stmts(stmts, &mut by);
        let first = siblings.len();
        siblings.extend_from_slice(&self.siblings);
        siblings[first..]
            .iter_mut()
            .for_each(|id| id.shift(&mut by));
    }

    fn paste_exprs(&self, pool: &mut ExprPool, by: &mut By<'_, false>) {
        append(&mut pool.nodes, &self.exprs, by);
        append(&mut pool.lists, &self.expr_lists, by);
        append(&mut pool.preproc_ifs, &self.preproc_ifs, by);
        append(&mut pool.type_args, &self.type_args, by);
        append(&mut pool.argument_modes, &self.argument_modes, by);
    }

    fn paste_stmts(&self, pool: &mut StmtPool, by: &mut By<'_, false>) {
        append(&mut pool.nodes, &self.stmts, by);
        append(&mut pool.lists, &self.stmt_lists, by);
        append(&mut pool.assigns, &self.assigns, by);
        append(&mut pool.run_args, &self.run_args, by);
        append(&mut pool.header_records, &self.header_records, by);
        append(&mut pool.join_records, &self.join_records, by);
        append(&mut pool.query_records, &self.query_records, by);
    }
}

fn append<T: Clone + Shift>(pool: &mut Vec<T>, items: &[T], by: &mut By<'_, false>) {
    pool.extend(items.iter().map(|item| {
        let mut item = item.clone();
        item.shift(by);
        item
    }));
}

/// Move a value by the offsets of `by`.
///
/// A cut moves no handle: it only renames the names. The nodes keep the handles
/// of their parse until a paste.
trait Shift {
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>);
}

macro_rules! fixed {
    ($($ty:ty),* $(,)?) => {
        $(impl Shift for $ty {
            #[inline]
            fn shift<const CUT: bool>(&mut self, _: &mut By<'_, CUT>) {}
        })*
    };
}

fixed!(
    bool,
    u32,
    i32,
    String,
    Box<str>,
    Decimal,
    AccessModifier,
    CloseKind,
    CreateTargetKind,
    DbTriggerEvent,
    DeleteObjectKind,
    FindType,
    HandleParamKind,
    HandlePassingOptions,
    HeaderStrength,
    Lead,
    LockType,
    ParameterDirection,
    SortDirection,
    StreamDirection,
    UsingSource,
    AnnotationValue,
);

impl<T: Shift> Shift for Option<T> {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        if let Some(value) = self {
            value.shift(by);
        }
    }
}

impl<T: Shift> Shift for Vec<T> {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        self.iter_mut().for_each(|item| item.shift(by));
    }
}

impl<T: Shift> Shift for Box<[T]> {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        self.iter_mut().for_each(|item| item.shift(by));
    }
}

impl<T: Shift> Shift for Box<T> {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        (**self).shift(by);
    }
}

impl<T: Shift, U: Shift> Shift for (T, U) {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        self.0.shift(by);
        self.1.shift(by);
    }
}

impl<T: Shift> Shift for [T; 2] {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        self.iter_mut().for_each(|item| item.shift(by));
    }
}

impl Shift for Span {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        if *self != Span::DUMMY {
            self.start = self.start.wrapping_add(by.byte);
            self.end = self.end.wrapping_add(by.byte);
        }
    }
}

impl Shift for NodeId {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        if *self != NodeId::DUMMY {
            *self = NodeId::from_u32(self.as_u32().wrapping_add(by.node));
        }
    }
}

impl Shift for NameId {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        if *self == NameId::DUMMY {
            return;
        }
        if CUT {
            match by.names.local.and_then(|local| local.get(self)) {
                Some(&own) => *self = own,
                None => by.odd = true,
            }
        } else {
            *self = by.names.interned[self.index()];
        }
    }
}

fn moved(index: usize, offset: u32) -> usize {
    count(index).wrapping_add(offset) as usize
}

macro_rules! handle {
    ($($ty:ident => $pool:ident),* $(,)?) => {
        $(impl Shift for $ty {
            #[inline]
            fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
                by.check(self.index(), 1, |mark| mark.$pool);
                *self = $ty::from_index(moved(self.index(), by.pools.$pool));
            }
        })*
    };
}

handle!(PreprocIfId => preproc_ifs, TypeArgsId => type_args);

impl Shift for ExprId {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        if *self != ExprId::DUMMY {
            by.check(self.index(), 1, |mark| mark.exprs);
            *self = ExprId::from_index(moved(self.index(), by.pools.exprs));
        }
    }
}

impl Shift for StmtId {
    #[inline]
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        if *self != StmtId::DUMMY {
            by.check(self.index(), 1, |mark| mark.stmts);
            *self = StmtId::from_index(moved(self.index(), by.pools.stmts));
        }
    }
}

macro_rules! list {
    ($($ty:ident => $pool:ident),* $(,)?) => {
        $(impl Shift for $ty {
            #[inline]
            fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
                // An empty list starts at 0 wherever it is.
                if self.len != 0 {
                    by.check(self.start as usize, self.len, |mark| mark.$pool);
                    self.start = self.start.wrapping_add(by.pools.$pool);
                }
            }
        })*
    };
}

list!(
    ExprList => expr_lists,
    StmtList => stmt_lists,
    AssignList => assigns,
    RunArgList => run_args,
    HeaderRecordList => header_records,
    JoinRecordList => join_records,
    QueryRecordList => query_records,
);

macro_rules! fields {
    ($($ty:ty { $($field:ident),* $(,)? })*) => {
        $(impl Shift for $ty {
            #[inline]
            fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
                let Self { $($field),* } = self;
                $($field.shift(by);)*
            }
        })*
    };
}

macro_rules! variants {
    ($ty:ty { $($variant:ident $(($($item:ident),*))? $({$($field:ident),* $(,)?})?),* $(,)? }) => {
        impl Shift for $ty {
            fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
                match self {
                    $(Self::$variant $(($($item),*))? $({$($field),*})? => {
                        $($($item.shift(by);)*)?
                        $($($field.shift(by);)*)?
                    })*
                }
            }
        }
    };
}

// A packed struct: its fields are read and written by value.
impl Shift for IntegerLiteral {
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        let IntegerLiteral { mut span, value } = *self;
        span.shift(by);
        *self = IntegerLiteral { span, value };
    }
}

fields! {
    Expression { id, kind, span }
    Identifier { span, name }
    DecimalLiteral { span, value }
    StringLiteral { span, value }
    BooleanLiteral { span, value }
    DateLiteral { span, text }
    UnknownLiteral { span }
    Statement { id, kind, span, skipped_tail }
    SkippedTail { names, span, dropped }
    TypeArgument { name, arguments }
    GenericClass { class, arguments }
    WhenBranch { values, body }
    RunArgument { direction, expression }
    DisplayItem { expression, when_condition }
    FrameField { name, type_source }
    TempTableField { name, type_source, validate, initial_value, extent, span }
    UseIndex { name, as_primary }
    TempTableIndex { name, is_primary, is_unique, is_word_index, fields }
    IndexField { name, direction }
    FileName { span, name }
    AssignPair { target, value }
    TempTableDef {
        name, no_undo, like_table, validate, access, is_static, use_indexes, fields, indexes,
        xml_options, is_new_shared, is_shared, is_new_global_shared,
    }
    DatasetDef {
        name, access, is_static, is_new_shared, is_shared, is_new_global_shared, serializable,
        non_serializable, xml_options, reference_only, buffers, data_relations,
        parent_id_relations,
    }
    TriggerProcedureDef { event, target, referencing, new_value, old_value_param }
    PropertyDef {
        access, is_static, is_abstract, name, data_type, extent, no_undo, get_body,
        get_parameters, get_span, set_body, set_parameters, set_span,
    }
    XmlSerializeOptions {
        namespace_uri, namespace_prefix, xml_node_name, xml_node_type, serialize_name,
        serialize_hidden,
    }
    DataRelation {
        name, parent_buffer, child_buffer, relation_fields, reposition, nested,
        foreign_key_hidden, not_active, recursive,
    }
    ParentIdRelation {
        name, parent_buffer, child_buffer, id_field, parent_fields_before, parent_fields_after,
    }
    DataSourceBuffer { name, keys }
    HeaderRecord { name, strength, phrase }
    JoinRecord { name, phrase }
    QueryRecord { name, of, where_clause, phrase }
    CreateHandle {
        kind, handle, widget_pool, class, assignments, triggers, connect, for_table,
    }
    CreateAssignment { attribute, value }
    WidgetTrigger { id, events, action }
    CreateConnect { file }
    OnEventClause { events, widgets }
    TriggerReferencing { new_buffer, old_buffer, old_value }
    WidgetRef { name, qualifier }
    TriggerAssignParam { name, type_source, no_undo }
    Annotation { name, qualifier, attributes }
    AnnotationAttribute { name, value }
}

impl<T: Shift> Shift for PreprocIf<T> {
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        let PreprocIf {
            condition,
            then_branch,
            elseif_branches,
            else_branch,
        } = self;
        condition.shift(by);
        then_branch.shift(by);
        elseif_branches.shift(by);
        else_branch.shift(by);
    }
}

impl Shift for TypeArguments {
    fn shift<const CUT: bool>(&mut self, by: &mut By<'_, CUT>) {
        self.0.shift(by);
    }
}

variants!(Literal {
    Integer(a), Decimal(a), String(a), Boolean(a), Date(a), Unknown(a),
});

variants!(ExpressionKind {
    Literal(a), Identifier(a), Add(a, b), Minus(a, b), Multiply(a, b), Divide(a, b), Modulo(a, b),
    Equal(a, b), NotEqual(a, b), LessThan(a, b), LessThanOrEqual(a, b), GreaterThan(a, b),
    GreaterThanOrEqual(a, b), Begins(a, b), Matches(a, b), Contains(a, b), And(a, b), Or(a, b),
    Negate(a), Not(a), IfThenElse(a, b, c),
    FunctionCall { name, arguments },
    MemberAccess { object, member },
    MethodCall { object, method, arguments },
    ArrayAccess { array, index },
    FieldAccess { qualifier, field },
    IncludeReference { path_and_args, span },
    IncludeArgReference { index, span },
    PreprocReference(a), PreprocIf(a),
    New { class_name, type_arguments, arguments },
    CanFind { find_type, buffer, where_clause, lock_type, no_error },
});

variants!(StatementKind {
    VariableDeclaration {
        name, type_source, initial_value, no_undo, extent, access, is_static, is_new_shared,
        is_shared, is_new_global_shared,
    },
    VariableDeclarationList(a),
    Assignment { target, value },
    ExpressionStatement(a),
    Block(a),
    Do { loop_var, from, to, by, while_condition, transaction, on_actions, records, body },
    If { condition, then_branch, else_branch },
    Repeat { while_condition, on_actions, records, body },
    ForEach { buffer, of_relation, where_clause, lock_type, on_actions, joins, body },
    OpenQuery { query, records, by, max_rows },
    Find { find_type, buffer, of, key_value, where_clause, lock_type, no_error },
    Case { expression, when_branches, otherwise },
    Procedure { name, body, is_prototype, is_external },
    DefineParameter { direction, param_type },
    Run {
        target, arguments, in_handle, persistent, persistent_handle, asynchronous, async_handle,
        event_procedure, no_error,
    },
    IncludeReference { path_and_args, span },
    IncludeArgReference { index, span },
    Display { stream_name, items, except, frame, widget_options },
    Message { items, set_targets, fields },
    Put { stream_name, items },
    Export { stream_name, delimiter, items },
    Import { stream_name, delimiter, targets },
    Pause { duration, message },
    Down { stream_name, lines },
    Form { items, fields },
    Update { targets, options, fields },
    Set { targets, options, fields },
    PromptFor { stream_name, targets, options, fields },
    Get { get_type, query, lock, no_wait },
    Close { kind, target, status, handle },
    Reposition { query, operands, no_error },
    Clear { frame },
    Accumulate { expression, breaks },
    Color { stream_name, items },
    Operands { stream_name, reads, write },
    CopyLob { source, source_file, target, target_file, options, no_error },
    Apply { event, target },
    WaitFor { widgets },
    Enable { items },
    Disable { items },
    Hide { stream_name, items },
    View { stream_name, items },
    Up { stream_name, lines },
    DefineTempTable(a),
    DefineBuffer {
        name, target, preselect, label, access, is_static, xml_options, is_new_shared, is_shared,
        is_new_global_shared,
    },
    Catch { error_var, error_type, body },
    Finally { body },
    Throw(a),
    Assign { assignments },
    Function { name, return_type, body, prototype_parameters },
    Class {
        name, inherits, implements, is_abstract, is_final, use_widget_pool, type_parameters,
        supertype_arguments, body,
    },
    Method {
        access, is_static, is_abstract, is_override, is_final, return_type, extent, name,
        parameters, body,
    },
    Property(a),
    Constructor { access, is_static, parameters, body },
    Destructor { body },
    Interface { name, inherits, type_parameters, supertype_arguments, body },
    Using { id, type_name, name_span, source },
    Create { target, no_error },
    Delete { buffer, no_error },
    DeleteObject { kind, target, extra_targets, no_error },
    DeleteWidgetPool { name, no_error },
    CreateWidgetPool { name, persistent, no_error },
    Release { buffer, no_error },
    ReleaseObject { target, no_error },
    Validate { buffer, no_error },
    BufferCopy { source, target, assignments, no_error },
    BufferCompare { source, target, result_var, no_error },
    PreprocIf(a),
    PreprocDefine { name, value_span, is_global },
    PreprocUndefine { name },
    PreprocMessage { expression },
    DefineStream { name },
    DefineFrame { name, raw_span, fields },
    DefineWidget { name },
    DefineDataset(a),
    DefineDataSource { name, access, is_static, query, source_buffers },
    Publish { event_name, from_handle, arguments },
    Subscribe { subscriber, event_name, target, run_procedure, no_error },
    Unsubscribe { subscriber, event_name, in_handle },
    DefineEvent { access, is_static, is_abstract, is_override, name, delegate, parameters },
    StreamIo { direction, stream_name, operation },
    On { kind },
    TriggerProcedure(a),
    Leave(a), Next(a), Return(a), Empty,
    Skipped { names, may_reference_tables, lead },
    Annotation(a),
    Label { name, body },
});

variants!(DataType {
    Integer, Int64, Decimal, Character, Logical, Date, DateTime, DateTimeTz, Handle, Rowid, Recid,
    Raw, Memptr, Longchar, Clob, Blob, Com, Class(a), Generic(a), PreprocIf(a),
});

variants!(TypeSource { Explicit(a), Like { source } });
variants!(RunTarget { Literal { id, name, name_span }, Dynamic(a) });
variants!(StreamTarget { Expression(a), FileName(a) });
variants!(StreamOperation { From(a), To { target, append }, Through(a), Close });
variants!(BufferTarget { Table(a), TempTable(a) });
variants!(CreateTarget { Name(a), Handle(a) });
variants!(OnKind {
    UiEvent { clauses, anywhere, action },
    DbEvent { event, target, referencing, is_override, action },
    KeyRemap { key_label, key_function },
});
variants!(OnAction { Block(a), Revert, PersistentRun { procedure, in_handle, arguments } });
variants!(PersistentRunTarget { Name(a), Value(a) });
variants!(WidgetQualifier { InFrame(a), InBrowse(a) });
variants!(ParameterType {
    Variable { name, type_source, no_undo, extent },
    Handle { kind, name, passing },
    Buffer { name, target },
});
variants!(ParameterExtent { Indeterminate, Fixed(a), Unresolved(a) });
variants!(SubscribeTarget { InHandle(a), Anywhere });
variants!(DataSourceKeys { Fields(a), Rowid });

#[cfg(test)]
mod tests {
    use super::*;

    fn unknown() -> Expression {
        Expression::new(ExpressionKind::Literal(Literal::Unknown(UnknownLiteral {
            span: Span::DUMMY,
        })))
    }

    fn negate(operand: ExprId) -> Expression {
        Expression::new(ExpressionKind::Negate(operand))
    }

    /// `- (- unknown)`: node 0 is the operand of node 1, and node 1 of node 2.
    fn chain() -> ExprPool {
        let mut exprs = ExprPool::default();
        let operand = exprs.push(unknown());
        let inner = exprs.push(negate(operand));
        exprs.push(negate(inner));
        exprs
    }

    fn cut(exprs: &ExprPool, from: u32, to: u32) -> Option<PoolRun> {
        let mark = |exprs| RunMark {
            pools: PoolMark {
                exprs,
                ..PoolMark::default()
            },
            ..RunMark::default()
        };
        let pools = (exprs, &StmtPool::default(), &NameInterner::new());
        PoolRun::cut(pools, (mark(from), mark(to)), &[], 0)
    }

    #[test]
    fn a_run_with_a_handle_to_a_node_before_it_is_not_cut() {
        let exprs = chain();
        assert!(cut(&exprs, 0, 3).is_some());
        assert!(cut(&exprs, 1, 3).is_none());
        assert!(cut(&exprs, 2, 3).is_none());
    }

    #[test]
    fn a_run_with_a_handle_to_a_node_after_it_is_not_cut() {
        let mut exprs = ExprPool::default();
        exprs.push(negate(ExprId::from_index(1)));
        exprs.push(unknown());
        assert!(cut(&exprs, 0, 2).is_some());
        assert!(cut(&exprs, 0, 1).is_none());
    }
}
