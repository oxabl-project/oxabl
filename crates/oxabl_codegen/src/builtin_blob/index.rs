//! The order of the types and of the member names: both are sorted by the folded text, so the
//! reader can search them, and an id is the position in that order.

use std::collections::{BTreeMap, HashMap};

use oxabl_semantic::builtin::format::Group;

use super::model::CatalogModel;
use super::{Limits, WriteError, fold, too_many};

/// The sorted types. `order[id]` is the position in `CatalogModel::types`.
pub(super) struct TypeIndex {
    pub order: Vec<usize>,
    ids: HashMap<String, u32>,
}

impl TypeIndex {
    pub fn build(model: &CatalogModel, limits: Limits) -> Result<Self, WriteError> {
        let mut order: Vec<usize> = (0..model.types.len()).collect();
        order.sort_by_key(|&position| fold(&model.types[position].name));
        let mut ids = HashMap::with_capacity(order.len());
        for (id, &position) in order.iter().enumerate() {
            let name = &model.types[position].name;
            let id = u32::try_from(id).map_err(|_| too_many(Group::Types, order.len()))?;
            if name.len() > limits.type_name_bytes {
                return Err(WriteError::Invalid(format!(
                    "the type name `{name}` is over {} bytes",
                    limits.type_name_bytes
                )));
            }
            if ids.insert(fold(name), id).is_some() {
                return Err(WriteError::DuplicateType(name.clone()));
            }
        }
        Ok(Self { order, ids })
    }

    /// The id of a type by its name, in any case. `context` names the place for the message.
    pub fn id(&self, name: &str, context: &str) -> Result<u32, WriteError> {
        self.ids
            .get(&fold(name))
            .copied()
            .ok_or_else(|| WriteError::UnknownType {
                name: name.to_string(),
                context: context.to_string(),
            })
    }

    pub fn len(&self) -> usize {
        self.order.len()
    }
}

/// The member names: one for each folded text, spelled as the first row in the order of the
/// types and of the rows spells it, sorted by the folded text.
pub(super) struct Names {
    pub texts: Vec<String>,
    ids: HashMap<String, u32>,
}

impl Names {
    pub fn build(
        model: &CatalogModel,
        types: &TypeIndex,
        limits: Limits,
    ) -> Result<Self, WriteError> {
        let mut spelled: BTreeMap<String, &str> = BTreeMap::new();
        for &position in &types.order {
            for member in &model.types[position].members {
                if member.name.len() > limits.name_bytes {
                    return Err(WriteError::Invalid(format!(
                        "the member name `{}` is over {} bytes",
                        member.name, limits.name_bytes
                    )));
                }
                spelled.entry(fold(&member.name)).or_insert(&member.name);
            }
        }
        let mut texts = Vec::with_capacity(spelled.len());
        let mut ids = HashMap::with_capacity(spelled.len());
        for (folded, text) in spelled {
            let id = u32::try_from(texts.len()).map_err(|_| too_many(Group::Names, texts.len()))?;
            ids.insert(folded, id);
            texts.push(text.to_string());
        }
        Ok(Self { texts, ids })
    }

    pub fn id(&self, name: &str) -> Result<u32, WriteError> {
        self.ids
            .get(&fold(name))
            .copied()
            .ok_or_else(|| WriteError::Invalid(format!("the member name `{name}` is not interned")))
    }
}
