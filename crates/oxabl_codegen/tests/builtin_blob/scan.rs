//! The linear scan of a model that `members_named` must agree with, and a seeded generator of
//! large models. The scan follows the rule of the design in the plainest way: look at the
//! types by their distance from the type, nearest first, and drop a member that a nearer type
//! has with the same name, kind and parameter types and directions.

use std::collections::{HashMap, HashSet};

use oxabl_codegen::builtin_blob::{
    CatalogModel, ExtentModel, MemberModel, ParamModel, TypeModel, TypeRefModel,
};
use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::{BuiltinMemberKind, Catalog, ParamMode, PrimitiveTy};

/// A candidate: the distance of its owner, the owner and the row.
pub type Candidate = (usize, String, MemberModel);

fn key(member: &MemberModel) -> String {
    let params: Vec<String> = member
        .params
        .iter()
        .map(|p| format!("{:?}/{:?}", p.ty, p.mode))
        .collect();
    format!("{:?}|{}", member.kind, params.join(","))
}

/// The types of a model by their folded names.
pub type ByName<'m> = HashMap<String, &'m TypeModel>;

pub fn by_name(model: &CatalogModel) -> ByName<'_> {
    model
        .types
        .iter()
        .map(|ty| (ty.name.to_ascii_lowercase(), ty))
        .collect()
}

/// The candidates of `name` on the type, nearest first. With `hiding` off, a nearer member
/// hides nothing: it shows how much the rule removes.
pub fn scan(
    model: &CatalogModel,
    by_name: &ByName<'_>,
    (type_name, name, hiding): (&str, &str, bool),
) -> Vec<Candidate> {
    let shared = model.object_tail.as_ref().map(|n| n.to_ascii_lowercase());
    let mut seen: HashSet<String> = HashSet::from([type_name.to_ascii_lowercase()]);
    let mut layer = vec![by_name[&type_name.to_ascii_lowercase()]];
    let mut hidden: HashSet<String> = HashSet::new();
    let mut out = Vec::new();
    let mut distance = 0;
    while !layer.is_empty() {
        let mut found = Vec::new();
        let mut next = Vec::new();
        for ty in &layer {
            let is_shared = shared.as_deref() == Some(ty.name.to_ascii_lowercase().as_str());
            for member in &ty.members {
                let kind_ok =
                    !matches!(member.kind, BuiltinMemberKind::Constructor) && !member.is_implicit;
                let shown = !hiding || !hidden.contains(&key(member));
                if !is_shared && kind_ok && member.name.eq_ignore_ascii_case(name) && shown {
                    out.push((distance, ty.name.clone(), member.clone()));
                    found.push(key(member));
                }
            }
            for sup in ty.parent.iter().chain(&ty.interfaces) {
                if seen.insert(sup.to_ascii_lowercase()) {
                    next.push(by_name[&sup.to_ascii_lowercase()]);
                }
            }
        }
        hidden.extend(found);
        layer = next;
        distance += 1;
    }
    // The shared tail is not a level. A surface holds its rows only for a name that the levels
    // gave, and only the rows that no nearer row overrides: a type with a static `Equals` still
    // has the `Equals` of the object.
    let own = shared.as_deref() == Some(type_name.to_ascii_lowercase().as_str());
    if let (false, false, Some(root)) = (own, out.is_empty(), shared.as_ref()) {
        for member in &by_name[root].members {
            let kind_ok =
                !matches!(member.kind, BuiltinMemberKind::Constructor) && !member.is_implicit;
            let shown = !hiding || !hidden.contains(&key(member));
            if kind_ok && member.name.eq_ignore_ascii_case(name) && shown {
                out.push((distance, by_name[root].name.clone(), member.clone()));
            }
        }
    }
    out
}

/// What the catalog says for `name` on the type, as candidates with no distance.
pub fn catalog_candidates(
    catalog: &Catalog<'_>,
    type_name: &str,
    name: &str,
) -> Vec<(String, MemberModel)> {
    let (prefix, simple) = type_name.rsplit_once('.').unwrap_or(("", type_name));
    let ty = catalog
        .type_named(prefix, simple)
        .expect("the type is in the catalog");
    let Some(name_id) = catalog.member_name(name) else {
        return Vec::new();
    };
    catalog
        .members_named(ty, name_id)
        .into_iter()
        .map(|id| {
            let view = catalog.member(id);
            (
                catalog.ty(view.owner()).name().to_string(),
                super::readback::member(catalog, view),
            )
        })
        .collect()
}

/// The names that the scan tries: every member name of the model, in two spellings, and one
/// name that no row has.
pub fn all_names(model: &CatalogModel) -> Vec<String> {
    let mut names: HashSet<String> = model
        .types
        .iter()
        .flat_map(|ty| ty.members.iter().map(|m| m.name.to_ascii_lowercase()))
        .collect();
    names.insert("nosuchmember".to_string());
    let mut names: Vec<String> = names.into_iter().collect();
    names.sort();
    names
}

/// Check that `members_named` agrees with the scan for every type and name of the model.
///
/// Returns the number of pairs with two candidates or more, and the number of pairs where a
/// nearer member hid a farther one, so that a test can see that the model has what it needs.
pub fn assert_members_named_match(model: &CatalogModel, catalog: &Catalog<'_>) -> (usize, usize) {
    let names = all_names(model);
    let index = by_name(model);
    let (mut several, mut hidden_pairs) = (0, 0);
    for ty in &model.types {
        for name in &names {
            let expected = scan(model, &index, (&ty.name, name, true));
            several += usize::from(expected.len() > 1);
            let unhidden = scan(model, &index, (&ty.name, name, false));
            hidden_pairs += usize::from(unhidden.len() > expected.len());
            let found = catalog_candidates(catalog, &ty.name, &name.to_ascii_uppercase());
            assert_eq!(
                expected.len(),
                found.len(),
                "candidates of {name} on {}",
                ty.name
            );
            let distance_of: HashMap<&str, usize> = expected
                .iter()
                .map(|(d, owner, _)| (owner.as_str(), *d))
                .collect();
            let mut want: Vec<String> = expected
                .iter()
                .map(|(_, owner, row)| format!("{owner} {row:?}"))
                .collect();
            let mut got: Vec<String> = found
                .iter()
                .map(|(owner, row)| format!("{owner} {row:?}"))
                .collect();
            want.sort();
            got.sort();
            assert_eq!(want, got, "candidates of {name} on {}", ty.name);
            let distances: Vec<usize> = found
                .iter()
                .map(|(owner, _)| distance_of[owner.as_str()])
                .collect();
            assert!(
                distances.windows(2).all(|w| w[0] <= w[1]),
                "nearest first: {name} on {}",
                ty.name
            );
        }
    }
    (several, hidden_pairs)
}

/// A small generator, so the large model is the same on every run.
pub struct Seed(pub u64);

impl Seed {
    pub fn next(&mut self, bound: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        usize::try_from(self.0 % u64::try_from(bound).expect("a bound")).expect("a number")
    }
}

const PRIMITIVES: [PrimitiveTy; 6] = [
    PrimitiveTy::Integer,
    PrimitiveTy::Character,
    PrimitiveTy::Logical,
    PrimitiveTy::Decimal,
    PrimitiveTy::Handle,
    PrimitiveTy::Int64,
];

fn type_name(index: usize) -> String {
    format!("pk{}.T{index}", index % 7)
}

fn random_ref(seed: &mut Seed, count: usize) -> TypeRefModel {
    let extent = match seed.next(8) {
        0 => ExtentModel::Indeterminate,
        1 => ExtentModel::Fixed(u32::try_from(1 + seed.next(255)).expect("an extent")),
        _ => ExtentModel::Scalar,
    };
    match seed.next(10) {
        0 => TypeRefModel::Void,
        1 | 2 => TypeRefModel::Class(type_name(seed.next(count)), extent),
        _ => TypeRefModel::Primitive(PRIMITIVES[seed.next(PRIMITIVES.len())], extent),
    }
}

fn random_member(seed: &mut Seed, count: usize, names: usize) -> MemberModel {
    let kinds = [
        BuiltinMemberKind::Method,
        BuiltinMemberKind::Method,
        BuiltinMemberKind::Method,
        BuiltinMemberKind::Property,
        BuiltinMemberKind::Variable,
        BuiltinMemberKind::Event,
    ];
    let kind = kinds[seed.next(kinds.len())];
    let ty = match kind {
        BuiltinMemberKind::Event => TypeRefModel::Void,
        _ => random_ref(seed, count),
    };
    let mut member = MemberModel::new(&format!("Member{}", seed.next(names)), kind, ty);
    member.is_static = seed.next(5) == 0;
    member.is_docs_only = seed.next(40) == 0;
    if seed.next(6) == 0 {
        member.access = oxabl_semantic::builtin::AccessModifier::Protected;
    }
    if matches!(kind, BuiltinMemberKind::Method | BuiltinMemberKind::Event) {
        for position in 0..seed.next(3) {
            let mode = [ParamMode::Input, ParamMode::Output, ParamMode::InputOutput][seed.next(3)];
            member.params.push(ParamModel::new(
                &format!("p{position}"),
                mode,
                random_ref(seed, count),
            ));
        }
    }
    member
}

/// A model of `count` types: a tenth are interfaces, a class has a parent that comes before it
/// (the chain is at most 6 long) and up to two interfaces, and a type has up to eight rows whose
/// names come from a small pool, so that overrides and overloads are common.
pub fn random_model(count: usize, seed: u64) -> CatalogModel {
    let mut seed = Seed(seed);
    let mut model = CatalogModel::new((12, 8), oxabl_semantic::builtin::BlobSource::Shipped);
    let mut interfaces: Vec<usize> = Vec::new();
    // The depth of the parent chain of each class.
    let mut depth: HashMap<usize, usize> = HashMap::new();
    for index in 0..count {
        let is_interface = index % 10 == 3;
        let kind = if is_interface {
            ClassKind::Interface
        } else {
            ClassKind::Class
        };
        let mut ty = TypeModel::new(&type_name(index), kind);
        let mut own_depth = 0;
        if !is_interface {
            let parent = seed.next(index.max(1));
            if let Some(&parent_depth) = depth.get(&parent)
                && parent_depth < 6
            {
                ty.parent = Some(type_name(parent));
                own_depth = parent_depth + 1;
            }
        }
        for _ in 0..seed.next(3) {
            let Some(&iface) = interfaces.get(seed.next(interfaces.len().max(1))) else {
                break;
            };
            let name = type_name(iface);
            if !ty.interfaces.contains(&name) && (!is_interface || seed.next(2) == 0) {
                ty.interfaces.push(name);
            }
        }
        for _ in 0..seed.next(9) {
            ty.members.push(random_member(&mut seed, count, 40));
        }
        if is_interface {
            interfaces.push(index);
        } else {
            depth.insert(index, own_depth);
        }
        model.types.push(ty);
    }
    model.object_tail = model.types.first().map(|ty| ty.name.clone());
    model
}
