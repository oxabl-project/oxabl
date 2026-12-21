//! Facts of the shipped catalog, `crates/oxabl_semantic/src/builtin_catalog.bin`
//! (`docs/design/builtin-data-layout.md`). A change of the join, the reflected catalog, the crawl
//! or the committed blob that loses one of these facts fails here.

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::Path;

use oxabl_codegen::builtin_join::{build, join};
use oxabl_semantic::builtin::{
    AccessModifier, BuiltinMemberId, BuiltinMemberKind, BuiltinType, BuiltinTypeId, Catalog,
    Extent, PrimitiveTy, Tail,
};

fn root() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

fn catalog() -> &'static Catalog<'static> {
    Catalog::shipped()
}

fn type_id(qualified: &str) -> BuiltinTypeId {
    let (prefix, name) = qualified.rsplit_once('.').expect("a qualified name");
    catalog()
        .type_named(prefix, name)
        .unwrap_or_else(|| panic!("{qualified} is in the catalog"))
}

fn members_of(qualified: &str, name: &str) -> Vec<BuiltinMemberId> {
    let cat = catalog();
    let id = cat
        .member_name(name)
        .unwrap_or_else(|| panic!("{name} is a member name"));
    cat.members_named(type_id(qualified), id)
        .into_iter()
        .collect()
}

fn one_member(qualified: &str, name: &str) -> BuiltinMemberId {
    let found = members_of(qualified, name);
    assert_eq!(found.len(), 1, "{qualified}:{name}");
    found[0]
}

#[test]
fn the_shipped_blob_is_the_join_of_the_committed_files() {
    let read = |path: &str| fs::read_to_string(root().join(path)).expect("a committed file");
    let built = build(
        &read("resources/progress_builtin_reflected.json"),
        &read("resources/progress_builtin_classes.json"),
    )
    .expect("the committed files join");
    let shipped = fs::read(root().join("crates/oxabl_semantic/src/builtin_catalog.bin"))
        .expect("the shipped blob");
    assert!(built.bytes == shipped, "the shipped blob is not the join");
    assert_eq!(
        built.report.text(),
        read("resources/progress_builtin_join.txt"),
        "the join report is not the join"
    );
}

#[test]
fn the_checked_in_index_records_every_bundle() {
    let read = |path: &str| fs::read_to_string(root().join(path)).expect("a committed file");
    let crawl = read("resources/progress_builtin_classes.json");
    // The join refuses a bundle of `bundle_ids` with no complete record.
    join(&read("resources/progress_builtin_reflected.json"), &crawl)
        .unwrap_or_else(|why| panic!("{why}"));
    let index: serde_json::Value = serde_json::from_str(&crawl).expect("the crawl is JSON");
    let bundles = serde_json::json!(["openedge-abl-api-reference-128", "abl-reference"]);
    assert_eq!(index["bundle_ids"], bundles);
    assert_eq!(index["crawls"].as_array().map(Vec::len), Some(2));
}

#[test]
fn byte_bucket_put_bytes_has_four_overloads() {
    assert_eq!(members_of("OpenEdge.Core.ByteBucket", "PutBytes").len(), 4);
}

#[test]
fn the_character_array_holder_value_is_an_indeterminate_character_extent() {
    let cat = catalog();
    let value = one_member("Ccs.Common.Support.ICharacterArrayHolder", "Value");
    assert_eq!(
        cat.member(value).ty(),
        BuiltinType::Primitive(PrimitiveTy::Character, Extent::Indeterminate)
    );
}

#[test]
fn the_value_of_a_memptr_is_the_primitive_and_not_the_class() {
    let cat = catalog();
    let value = one_member("OpenEdge.Core.Memptr", "Value");
    assert_eq!(
        cat.member(value).ty(),
        BuiltinType::Primitive(PrimitiveTy::Memptr, Extent::Scalar)
    );
}

#[test]
fn json_object_get_names_returns_a_character_extent() {
    let cat = catalog();
    let names = members_of("Progress.Json.ObjectModel.JsonObject", "GetNames");
    assert!(!names.is_empty());
    for id in names {
        assert_eq!(
            cat.member(id).ty(),
            BuiltinType::Primitive(PrimitiveTy::Character, Extent::Indeterminate)
        );
    }
}

#[test]
fn app_error_has_its_own_members() {
    let cat = catalog();
    let app_error = cat.ty(type_id("Progress.Lang.AppError"));
    let own: Vec<String> = app_error
        .own_members()
        .into_iter()
        .map(|id| cat.member(id).name().to_string())
        .collect();
    for wanted in ["AddMessage", "RemoveMessage", "ReturnValue"] {
        assert!(own.iter().any(|name| name == wanted), "{wanted} in {own:?}");
    }
    let constructors = cat.constructors(type_id("Progress.Lang.AppError"));
    assert_eq!(constructors.len(), 3);
    assert_eq!(app_error.parent(), Some(type_id("Progress.Lang.ProError")));
}

#[test]
fn can_new_is_a_class_that_is_not_abstract_and_has_a_public_constructor() {
    let cat = catalog();
    for name in [
        "Progress.Lang.Enum",
        "Progress.Lang.FlagsEnum",
        "Progress.Lang.Class",
        "OpenEdge.BusinessLogic.BusinessEntity",
    ] {
        assert!(!cat.ty(type_id(name)).can_new(), "{name}");
    }
    assert!(cat.ty(type_id("Progress.Lang.AppError")).can_new());
}

#[test]
fn the_hash_algorithm_enum_has_sha_256_as_two() {
    let cat = catalog();
    let algorithms = cat.ty(type_id("OpenEdge.Core.HashAlgorithmEnum"));
    let sha = algorithms
        .enum_values()
        .find(|(id, _)| cat.member(*id).name() == "SHA-256");
    assert_eq!(sha.map(|(_, value)| value), Some(2));
}

#[test]
fn a_list_has_the_collection_among_its_interfaces() {
    let cat = catalog();
    let list = cat.ty(type_id("OpenEdge.Core.Collections.IList"));
    let collection = type_id("OpenEdge.Core.Collections.ICollection");
    assert!(list.interfaces().any(|id| id == collection));
    assert!(list.is_subtype_of(collection));
}

#[test]
fn the_enum_tails_hold_the_implicit_rows() {
    let cat = catalog();
    let get_enum = cat.member_name("GetEnum").expect("a name");
    assert_eq!(cat.tail_named(Tail::Enum, get_enum).len(), 2);
    for name in ["SetFlag", "UnsetFlag", "ToggleFlag"] {
        let id = cat.member_name(name).expect("a name");
        assert_eq!(cat.tail_named(Tail::FlagsEnum, id).len(), 1, "{name}");
    }
    let to_string = cat.member_name("ToString").expect("a name");
    assert!(!cat.tail_named(Tail::Object, to_string).is_empty());
}

#[test]
fn a_protected_member_stays_in_the_catalog_with_its_access() {
    let cat = catalog();
    let found = members_of("OpenEdge.Net.HTTP.HttpClient", "RequestTraceStart");
    assert!(!found.is_empty());
    assert!(
        found
            .iter()
            .all(|id| cat.member(*id).access() == AccessModifier::Protected)
    );
}

/// The members of a surface by an independent walk of the levels (`docs/design/builtin-data-layout.md`,
/// "Surfaces"): the type, then its parent and interfaces, layer by layer. A member hides a member
/// of the same name, kind and parameter types and directions at a greater distance. The rows of
/// `Progress.Lang.Object` are not a level: the surface holds a row of it only for a name that the
/// walk found, and only when no nearer row overrides it.
fn walked(cat: &Catalog<'_>, start: BuiltinTypeId, object: BuiltinTypeId) -> Vec<BuiltinMemberId> {
    let mut seen: HashSet<BuiltinTypeId> = HashSet::from([start]);
    let mut layer = vec![start];
    let mut hidden: HashSet<String> = HashSet::new();
    let mut found: Vec<(u32, BuiltinMemberId)> = Vec::new();
    while !layer.is_empty() {
        let mut keys = Vec::new();
        for &ty in &layer {
            if ty == object {
                continue;
            }
            for id in cat.ty(ty).own_members() {
                let row = cat.member(id);
                if row.kind() == BuiltinMemberKind::Constructor || row.is_implicit() {
                    continue;
                }
                let params: Vec<_> = row.params().map(|p| (p.ty, p.mode)).collect();
                let key = format!("{} {:?} {params:?}", row.name_id().index(), row.kind());
                if !hidden.contains(&key) {
                    found.push((row.name_id().index(), id));
                    keys.push(key);
                }
            }
        }
        hidden.extend(keys);
        let mut next = Vec::new();
        for &ty in &layer {
            let view = cat.ty(ty);
            for sup in view.parent().into_iter().chain(view.interfaces()) {
                if seen.insert(sup) {
                    next.push(sup);
                }
            }
        }
        layer = next;
    }
    let held: HashSet<u32> = found.iter().map(|&(name, _)| name).collect();
    if start != object {
        for id in cat.ty(object).own_members() {
            let row = cat.member(id);
            if row.kind() == BuiltinMemberKind::Constructor || row.is_implicit() {
                continue;
            }
            let params: Vec<_> = row.params().map(|p| (p.ty, p.mode)).collect();
            let key = format!("{} {:?} {params:?}", row.name_id().index(), row.kind());
            if held.contains(&row.name_id().index()) && !hidden.contains(&key) {
                found.push((row.name_id().index(), id));
            }
        }
    }
    found.sort_by_key(|&(name, _)| name);
    found.into_iter().map(|(_, id)| id).collect()
}

#[test]
fn the_flattened_surface_of_every_type_is_a_walk_of_its_levels() {
    let cat = catalog();
    let object = type_id("Progress.Lang.Object");
    let mut entries = 0usize;
    for ty in cat.types() {
        let expected = walked(cat, ty, object);
        let actual: Vec<BuiltinMemberId> = cat.surface(ty).into_iter().collect();
        assert_eq!(actual, expected, "{}", cat.ty(ty).name());
        entries += actual.len();
    }
    assert!(entries > 40_000, "the surfaces hold {entries} entries");
}

/// A type with a member of the name of a member of `Progress.Lang.Object` keeps the rows of the
/// object that the member does not override (`docs/design/builtin-data-layout.md`, "Surfaces").
#[test]
fn a_type_with_a_static_equals_keeps_the_instance_equals_of_the_object() {
    let cat = catalog();
    let object = type_id("Progress.Lang.Object");
    let shape = |ty: &str, name: &str| -> Vec<(BuiltinTypeId, usize, bool)> {
        members_of(ty, name)
            .into_iter()
            .map(|id| {
                let row = cat.member(id);
                (row.owner(), row.params().len(), row.is_static())
            })
            .collect()
    };
    // `Assert` has 15 static `Equals` overloads and no instance one.
    let equals = shape("OpenEdge.Core.Assert", "Equals");
    assert!(equals.iter().filter(|row| row.0 != object && row.2).count() >= 15);
    assert_eq!(
        equals
            .iter()
            .filter(|row| row.0 == object)
            .collect::<Vec<_>>(),
        [&(object, 1, false)],
        "the instance Equals(Object)"
    );
    // The object rows come after the rows of the type, so the nearer rows stay first.
    assert_eq!(equals.last().map(|row| row.0), Some(object));
    // `IOModeHelper` has a static `ToString` of 2 parameters.
    let to_string = shape("OpenEdge.Core.IOModeHelper", "ToString");
    assert!(to_string.contains(&(object, 0, false)), "{to_string:?}");
    assert!(to_string.iter().any(|row| row.0 != object && row.1 == 2));
    // `Class` has a static `GetClass(CHARACTER)` and the instance `GetClass()` of the object.
    let get_class = shape("Progress.Lang.Class", "GetClass");
    assert!(get_class.contains(&(object, 0, false)), "{get_class:?}");
    assert!(get_class.iter().any(|row| row.0 != object && row.2));
    // A type that overrides `ToString()` has the override alone for that signature.
    let overridden = shape("OpenEdge.Core.String", "ToString");
    assert_eq!(
        overridden.iter().filter(|row| row.1 == 0).count(),
        1,
        "{overridden:?}"
    );
    // A name that the surface lacks stays in the tail.
    let clone = cat.member_name("Clone").expect("a name");
    assert!(
        cat.members_named(type_id("OpenEdge.Core.Assert"), clone)
            .is_empty()
    );
    assert!(!cat.tail_named(Tail::Object, clone).is_empty());
}

#[test]
fn the_ancestors_of_every_type_are_the_closure_of_its_direct_supertypes() {
    let cat = catalog();
    for ty in cat.types() {
        let mut closure: HashSet<BuiltinTypeId> = HashSet::new();
        let mut pending = vec![ty];
        while let Some(at) = pending.pop() {
            let view = cat.ty(at);
            for sup in view.parent().into_iter().chain(view.interfaces()) {
                if closure.insert(sup) {
                    pending.push(sup);
                }
            }
        }
        let ancestors: HashSet<BuiltinTypeId> = cat.ty(ty).ancestors().collect();
        assert_eq!(ancestors, closure, "{}", cat.ty(ty).name());
    }
}

#[test]
fn every_name_of_a_row_is_found_again_by_its_text() {
    let cat = catalog();
    let mut by_text: HashMap<String, u32> = HashMap::new();
    for id in cat.members() {
        let row = cat.member(id);
        let found = cat.member_name(row.name()).expect("a row name is a name");
        assert_eq!(found, row.name_id());
        by_text.insert(row.name().to_ascii_lowercase(), found.index());
    }
    assert_eq!(by_text.len(), cat.name_count() as usize);
}

/// The folded text of every name that the catalog holds is found in any case, and a text that is
/// not a name is not: the text with one byte more or less, an empty text and a text of one byte.
#[test]
fn a_member_name_is_found_in_any_case_and_a_near_miss_is_not() {
    let cat = catalog();
    let names: HashSet<String> = cat
        .members()
        .map(|id| cat.member(id).name().to_ascii_lowercase())
        .collect();
    for id in cat.members() {
        let name = cat.member(id).name();
        for text in [name.to_ascii_lowercase(), name.to_ascii_uppercase()] {
            assert_eq!(
                cat.member_name(&text),
                Some(cat.member(id).name_id()),
                "{text}"
            );
        }
        let longer = format!("{name}x");
        assert_eq!(
            cat.member_name(&longer).is_some(),
            names.contains(&longer.to_ascii_lowercase())
        );
        let shorter = &name[..name.len() - 1];
        assert_eq!(
            cat.member_name(shorter).is_some(),
            names.contains(&shorter.to_ascii_lowercase())
        );
    }
    for text in ["", "g", "~", "\u{00fc}ber", "zzzzzz"] {
        assert_eq!(
            cat.member_name(text).is_some(),
            names.contains(text),
            "{text}"
        );
    }
}

/// Every type is found by its name in any case, with or without generic arguments, and a name
/// with one byte more or less is not a type.
#[test]
fn a_type_is_found_in_any_case_and_a_near_miss_is_not() {
    let cat = catalog();
    let names: HashSet<String> = cat
        .types()
        .map(|id| cat.ty(id).name().to_ascii_lowercase())
        .collect();
    for id in cat.types() {
        let name = cat.ty(id).name();
        let split = |text: &str| {
            let (prefix, simple) = text.rsplit_once('.').unwrap_or(("", text));
            (prefix.to_string(), simple.to_string())
        };
        for text in [
            name.to_string(),
            name.to_ascii_lowercase(),
            name.to_ascii_uppercase(),
        ] {
            let (prefix, simple) = split(&text);
            assert_eq!(cat.type_named(&prefix, &simple), Some(id), "{text}");
            assert_eq!(
                cat.type_named(&prefix, &format!("{simple}<T>")),
                Some(id),
                "{text}"
            );
        }
        for near in [format!("{name}x"), name[..name.len() - 1].to_string()] {
            let (prefix, simple) = split(&near);
            assert_eq!(
                cat.type_named(&prefix, &simple).is_some(),
                names.contains(&near.to_ascii_lowercase()),
                "{near}"
            );
        }
    }
    assert_eq!(cat.type_named("", ""), None);
    assert_eq!(cat.type_named("Progress.Lang", ""), None);
    assert_eq!(cat.type_named("", &"a".repeat(1000)), None);
}
