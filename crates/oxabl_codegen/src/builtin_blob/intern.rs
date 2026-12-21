//! The pools that rows point into: strings, type references, parameter lists and generic
//! instances. Each value is stored once, in the order of the first use. The writer visits the
//! types and the rows in their sorted order, so the same model gives the same bytes.

use std::collections::HashMap;

use oxabl_semantic::builtin::format::{MAX_EXTENT, PRIMITIVES, RefKind, pack_ref, param_mode};
use oxabl_semantic::builtin::{Extent, ParamMode};

use super::WriteError;
use super::index::TypeIndex;
use super::model::{ExtentModel, ParamModel, TypeRefModel};

/// One parameter of a list, as the columns hold it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct ParamRow {
    pub name: u32,
    pub ty: u32,
    pub mode: u32,
}

#[derive(Default)]
pub(super) struct Pools {
    pub strings: Vec<String>,
    string_ids: HashMap<String, u32>,
    pub refs: Vec<u32>,
    ref_ids: HashMap<u32, u32>,
    /// A generic instance: its base type and the ids of its argument references.
    pub instances: Vec<(u32, Vec<u32>)>,
    instance_ids: HashMap<(u32, Vec<u32>), u32>,
    pub lists: Vec<Vec<ParamRow>>,
    list_ids: HashMap<Vec<ParamRow>, u32>,
}

fn next_id(count: usize) -> Result<u32, WriteError> {
    u32::try_from(count).map_err(|_| WriteError::Invalid("a pool is over 2^32 entries".into()))
}

impl Pools {
    pub fn string(&mut self, text: &str) -> Result<u32, WriteError> {
        if let Some(&id) = self.string_ids.get(text) {
            return Ok(id);
        }
        let id = next_id(self.strings.len())?;
        self.strings.push(text.to_string());
        self.string_ids.insert(text.to_string(), id);
        Ok(id)
    }

    /// The id of a type reference. `context` names the place for the message.
    pub fn type_ref(
        &mut self,
        ty: &TypeRefModel,
        types: &TypeIndex,
        context: &str,
    ) -> Result<u32, WriteError> {
        let (kind, extent, payload) = match ty {
            TypeRefModel::Void => (RefKind::Void, ExtentModel::Scalar, 0),
            TypeRefModel::Any => (RefKind::Any, ExtentModel::Scalar, 0),
            TypeRefModel::SelfType => (RefKind::SelfType, ExtentModel::Scalar, 0),
            TypeRefModel::Unknown => (RefKind::Unknown, ExtentModel::Scalar, 0),
            TypeRefModel::Shape(shape) => (RefKind::Shape, ExtentModel::Scalar, shape.bits()),
            TypeRefModel::Primitive(primitive, extent) => {
                let at = PRIMITIVES.iter().position(|p| p == primitive);
                let at = at.ok_or_else(|| WriteError::Invalid("an unknown primitive".into()))?;
                (RefKind::Primitive, *extent, next_id(at)?)
            }
            TypeRefModel::Class(name, extent) => {
                (RefKind::Class, *extent, types.id(name, context)?)
            }
            TypeRefModel::TypeParam(index, extent) => {
                (RefKind::TypeParam, *extent, u32::from(*index))
            }
            TypeRefModel::External(text, extent) => {
                (RefKind::External, *extent, self.string(text)?)
            }
            TypeRefModel::GenericInstance { base, args, extent } => {
                let instance = self.instance(base, args, types, context)?;
                (RefKind::GenericInstance, *extent, instance)
            }
        };
        let packed = pack_ref(kind, extent_of(extent, context)?, payload).ok_or_else(|| {
            WriteError::Invalid(format!("{context}: a type reference does not fit"))
        })?;
        self.reference(packed)
    }

    fn reference(&mut self, packed: u32) -> Result<u32, WriteError> {
        if let Some(&id) = self.ref_ids.get(&packed) {
            return Ok(id);
        }
        let id = next_id(self.refs.len())?;
        self.refs.push(packed);
        self.ref_ids.insert(packed, id);
        Ok(id)
    }

    fn instance(
        &mut self,
        base: &str,
        args: &[TypeRefModel],
        types: &TypeIndex,
        context: &str,
    ) -> Result<u32, WriteError> {
        let base = types.id(base, context)?;
        let mut ids = Vec::with_capacity(args.len());
        for arg in args {
            if matches!(arg, TypeRefModel::GenericInstance { .. }) {
                return Err(WriteError::Invalid(format!(
                    "{context}: an argument of a generic instance is a generic instance"
                )));
            }
            ids.push(self.type_ref(arg, types, context)?);
        }
        let key = (base, ids);
        if let Some(&id) = self.instance_ids.get(&key) {
            return Ok(id);
        }
        let id = next_id(self.instances.len())?;
        self.instances.push(key.clone());
        self.instance_ids.insert(key, id);
        Ok(id)
    }

    /// The id of a list of parameters.
    pub fn list(
        &mut self,
        params: &[ParamModel],
        types: &TypeIndex,
        context: &str,
    ) -> Result<u32, WriteError> {
        let mut rows = Vec::with_capacity(params.len());
        for param in params {
            let name = self.string(&param.name)?;
            let ty = self.type_ref(&param.ty, types, context)?;
            rows.push(ParamRow {
                name,
                ty,
                mode: mode_bits(param),
            });
        }
        if let Some(&id) = self.list_ids.get(&rows) {
            return Ok(id);
        }
        let id = next_id(self.lists.len())?;
        self.lists.push(rows.clone());
        self.list_ids.insert(rows, id);
        Ok(id)
    }
}

fn extent_of(extent: ExtentModel, context: &str) -> Result<Extent, WriteError> {
    match extent {
        ExtentModel::Scalar => Ok(Extent::Scalar),
        ExtentModel::Indeterminate => Ok(Extent::Indeterminate),
        ExtentModel::Fixed(count) => match u8::try_from(count) {
            Ok(count) if count != 0 => Ok(Extent::Fixed(count)),
            _ => Err(WriteError::ExtentOutOfRange {
                context: context.to_string(),
                extent: count,
            }),
        },
    }
}

const _: () = assert!(MAX_EXTENT == 255);

fn mode_bits(param: &ParamModel) -> u32 {
    let direction = match param.mode {
        Some(ParamMode::Input) => 0,
        Some(ParamMode::Output) => 1,
        Some(ParamMode::InputOutput) => 2,
        None => 3,
    };
    let mut bits = direction;
    for (set, bit) in [
        (param.append, param_mode::APPEND),
        (param.bind, param_mode::BIND),
        (param.by_reference, param_mode::BY_REFERENCE),
    ] {
        if set {
            bits |= bit;
        }
    }
    bits
}
