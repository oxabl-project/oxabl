//! The generic rule: the members of a generic type come from the bare run
//! (`List`), and its type parameters from two closed runs (`List<A,B,C>`).
//!
//! A position of a type shows a type parameter `i` when run A gives the
//! sentinel `A[i]` there and run B gives the sentinel `B[i]`. Two equal class
//! names are a class, also when the name is a sentinel. Any other difference
//! is an error.

use super::dump::{Located, Member, Node, Param, Reflected, Ty, fail, fold};
use std::collections::BTreeMap;

/// The classes that run A and run B put at type parameters 1 to 3.
pub const SENTINELS_A: [&str; 3] = [
    "Progress.Lang.AppError",
    "Progress.Lang.SysError",
    "Progress.Lang.SoapFaultError",
];
pub const SENTINELS_B: [&str; 3] = [
    "Progress.Json.ObjectModel.JsonObject",
    "Progress.Json.ObjectModel.JsonArray",
    "Progress.Lang.ParameterList",
];

/// The type with its type parameters read. `params` is the number of type
/// parameters (1 to 3).
pub fn combine(
    bare: &Reflected,
    run_a: &Reflected,
    run_b: &Reflected,
    params: usize,
) -> Result<Reflected, String> {
    assert!((1..=SENTINELS_A.len()).contains(&params));
    let closed = |run: &Reflected, sentinels: &[&str], which: &str| {
        let line = bare.line;
        let right = run.name_args.len() == params
            && run.name_args.iter().zip(sentinels).all(|(arg, sentinel)| {
                matches!(arg, Node::Class { name, args }
                    if args.is_empty() && fold(name) == fold(sentinel))
            });
        if fold(&run.name) != fold(&bare.name) || !right {
            return fail(
                line,
                format!("run {which} of `{}` has the wrong closed name", bare.name),
            );
        }
        if run.kind != bare.kind {
            return fail(
                line,
                format!("run {which} of `{}` has another kind", bare.name),
            );
        }
        Ok(())
    };
    closed(run_a, &SENTINELS_A, "A")?;
    closed(run_b, &SENTINELS_B, "B")?;

    let members = pair_up(
        &run_a.members,
        &run_b.members,
        |m| member_key(&m.value),
        |a, b| merge_member(a, b, params),
    )?;
    check_against_bare(bare, &members)?;
    let implements = pair_up(
        &run_a.implements,
        &run_b.implements,
        |_| String::new(),
        |a, b| {
            merge_node(a.line, &a.value, &b.value, params).map(|value| Located {
                line: a.line,
                value,
            })
        },
    )?;
    if implements.len() != bare.implements.len() {
        return fail(
            bare.line,
            format!(
                "`{}` has another number of interfaces in its runs",
                bare.name
            ),
        );
    }
    let mut merged = bare.clone();
    merged.members = members;
    merged.implements = implements;
    merged.super_class = match (&run_a.super_class, &run_b.super_class) {
        (None, None) => None,
        (Some(a), Some(b)) => Some(Located {
            line: a.line,
            value: merge_node(a.line, &a.value, &b.value, params)?,
        }),
        _ => {
            return fail(
                bare.line,
                format!("`{}` has a superclass in one run only", bare.name),
            );
        }
    };
    Ok(merged)
}

/// The bare run gives the members: each one needs a counterpart in the
/// merged runs, and the runs add none.
fn check_against_bare(bare: &Reflected, merged: &[Located<Member>]) -> Result<(), String> {
    let mut want: Vec<(String, usize)> = bare
        .members
        .iter()
        .map(|m| (member_key(&m.value), m.line))
        .collect();
    let mut have: Vec<String> = merged.iter().map(|m| member_key(&m.value)).collect();
    want.sort();
    have.sort();
    for (index, (key, line)) in want.iter().enumerate() {
        if have.get(index) != Some(key) {
            return fail(
                *line,
                format!(
                    "the bare run of `{}` has a member that the closed runs do not have",
                    bare.name
                ),
            );
        }
    }
    if have.len() != want.len() {
        return fail(
            bare.line,
            format!(
                "the closed runs of `{}` have members that the bare run does not have",
                bare.name
            ),
        );
    }
    Ok(())
}

/// The part of a member that no type parameter changes.
fn member_key(m: &Member) -> String {
    let skeleton = |ty: &Ty| format!("{:?}/{:?}/{}", ty.data, ty.extent, ty.class.is_some());
    let params: Vec<String> = m
        .params
        .iter()
        .map(|p| format!("{:?}:{}:{}", p.mode, p.name, skeleton(&p.ty)))
        .collect();
    format!(
        "{:?} {} {:?} {:?} {:?} {:?} {} ({})",
        m.kind,
        fold(&m.name),
        m.access,
        m.flags,
        m.getter,
        m.setter,
        m.ty.as_ref().map_or(String::new(), skeleton),
        params.join(";"),
    )
}

fn merge_member(
    a: &Located<Member>,
    b: &Located<Member>,
    params: usize,
) -> Result<Located<Member>, String> {
    let line = a.line;
    let (x, y) = (&a.value, &b.value);
    if member_key(x) != member_key(y) {
        return fail(
            line,
            format!("the members `{}` of the two runs differ", x.name),
        );
    }
    let ty = match (&x.ty, &y.ty) {
        (Some(p), Some(q)) => Some(merge_ty(line, p, q, params)?),
        _ => None,
    };
    let merged: Result<Vec<Param>, String> = x
        .params
        .iter()
        .zip(&y.params)
        .map(|(p, q)| {
            Ok(Param {
                mode: p.mode,
                name: p.name.clone(),
                ty: merge_ty(line, &p.ty, &q.ty, params)?,
            })
        })
        .collect();
    let value = Member {
        kind: x.kind,
        name: x.name.clone(),
        access: x.access,
        flags: x.flags,
        ty,
        params: merged?,
        getter: x.getter,
        setter: x.setter,
    };
    Ok(Located { line, value })
}

fn merge_ty(line: usize, a: &Ty, b: &Ty, params: usize) -> Result<Ty, String> {
    if a.data != b.data || a.extent != b.extent {
        return fail(line, "the two runs give another data type or extent");
    }
    let class = match (&a.class, &b.class) {
        (None, None) => None,
        (Some(p), Some(q)) => Some(merge_node(line, p, q, params)?),
        _ => return fail(line, "the two runs give a class in one run only"),
    };
    Ok(Ty {
        data: a.data,
        class,
        extent: a.extent,
    })
}

fn merge_node(line: usize, a: &Node, b: &Node, params: usize) -> Result<Node, String> {
    let (
        Node::Class {
            name: left,
            args: left_args,
        },
        Node::Class {
            name: right,
            args: right_args,
        },
    ) = (a, b)
    else {
        return fail(line, "a type parameter in a run");
    };
    if fold(left) == fold(right) {
        if left_args.len() != right_args.len() {
            return fail(
                line,
                format!("`{left}` has another number of arguments in the two runs"),
            );
        }
        let args: Result<Vec<Node>, String> = left_args
            .iter()
            .zip(right_args)
            .map(|(p, q)| merge_node(line, p, q, params))
            .collect();
        return Ok(Node::Class {
            name: left.clone(),
            args: args?,
        });
    }
    let index = SENTINELS_A.iter().position(|s| fold(s) == fold(left));
    match index {
        Some(i)
            if i < params
                && fold(SENTINELS_B[i]) == fold(right)
                && left_args.is_empty()
                && right_args.is_empty() =>
        {
            Ok(Node::Param(i))
        }
        _ => fail(
            line,
            format!("the runs give `{left}` and `{right}` at one position"),
        ),
    }
}

/// The items of run A and of run B that share a key.
type Pair<'a, T> = (Vec<&'a Located<T>>, Vec<&'a Located<T>>);

/// Pair each item of run A with one of run B. Items with another key never
/// pair. Inside a key, an item pairs with the only counterpart that merges;
/// when none is unique, all the merges must give the same item.
fn pair_up<T: Clone + PartialEq>(
    run_a: &[Located<T>],
    run_b: &[Located<T>],
    key: impl Fn(&Located<T>) -> String,
    merge: impl Fn(&Located<T>, &Located<T>) -> Result<Located<T>, String>,
) -> Result<Vec<Located<T>>, String> {
    let mut groups: BTreeMap<String, Pair<T>> = BTreeMap::new();
    for item in run_a {
        groups.entry(key(item)).or_default().0.push(item);
    }
    for item in run_b {
        groups.entry(key(item)).or_default().1.push(item);
    }
    let mut merged = Vec::with_capacity(run_a.len());
    for (left, right) in groups.values() {
        let line = left.first().or(right.first()).map_or(1, |item| item.line);
        if left.len() != right.len() {
            return fail(line, "the two runs have another number of such members");
        }
        merged.extend(pair_group(left, right, &merge)?);
    }
    Ok(merged)
}

fn pair_group<T: Clone + PartialEq>(
    left: &[&Located<T>],
    right: &[&Located<T>],
    merge: &impl Fn(&Located<T>, &Located<T>) -> Result<Located<T>, String>,
) -> Result<Vec<Located<T>>, String> {
    let mut open_left: Vec<usize> = (0..left.len()).collect();
    let mut open_right: Vec<usize> = (0..right.len()).collect();
    let mut done = Vec::with_capacity(left.len());
    // Each round pairs one item or ends the loop.
    loop {
        let found = open_left.iter().find_map(|&i| {
            let mut options = open_right
                .iter()
                .filter_map(|&j| merge(left[i], right[j]).ok().map(|item| (j, item)));
            match (options.next(), options.next()) {
                (Some((j, item)), None) => Some((i, j, item)),
                _ => None,
            }
        });
        let Some((i, j, item)) = found else {
            break;
        };
        done.push(item);
        open_left.retain(|&x| x != i);
        open_right.retain(|&x| x != j);
    }
    if open_left.is_empty() {
        return Ok(done);
    }
    // Several items fit several counterparts: that is fine only when every
    // merge gives the same item.
    let mut all = Vec::new();
    for &i in &open_left {
        for &j in &open_right {
            all.push(merge(left[i], right[j])?);
        }
    }
    if all.windows(2).any(|pair| pair[0] != pair[1]) {
        return fail(
            left[open_left[0]].line,
            "the runs have overloads that this reader cannot pair",
        );
    }
    done.extend(all.into_iter().take(open_left.len()));
    Ok(done)
}
