//! Binary encoding of a compiled [`Program`], so that it can be compiled in one
//! process or WebAssembly instance and executed in another one.
//!
//! [`TypeNodeId`] and [`Symbol`] are keys of the session-global interner and have no
//! meaning outside of the instance that created them. They are written structurally
//! and interned again on decoding.

use serde::{Deserialize, Deserializer, Serialize, Serializer, de, ser};
use state_tree::tree::StateTreeSkeleton;

use super::{Program, bytecode::StateOffset};
use crate::interner::{Symbol, ToSymbol, TypeNodeId};
use crate::mir::StateType;
use crate::types::{PType, RecordTypeField, Type, TypeSchemeId};

/// Types nested deeper than this are regarded as cyclic and rejected.
const MAX_TYPE_DEPTH: usize = 256;

impl Program {
    /// Encode the program into bytes that are independent of the current session.
    pub fn to_bytes(&self) -> Result<Vec<u8>, String> {
        bincode::serialize(self).map_err(|e| e.to_string())
    }

    /// Decode a program made by [`Program::to_bytes`] of the same mimium version.
    pub fn from_bytes(bytes: &[u8]) -> Result<Self, String> {
        bincode::deserialize(bytes).map_err(|e| e.to_string())
    }
}

/// Session-independent counterpart of [`Type`].
#[derive(Serialize, Deserialize)]
enum PortableType {
    Primitive(PType),
    Array(Box<PortableType>),
    Tuple(Vec<PortableType>),
    Record(Vec<(String, PortableType, bool)>),
    Function(Box<PortableType>, Box<PortableType>),
    Ref(Box<PortableType>),
    Code(Box<PortableType>),
    Union(Vec<PortableType>),
    UserSum(String, Vec<(String, Option<PortableType>)>),
    Boxed(Box<PortableType>),
    TypeScheme(u64),
    TypeAlias(String),
    Any,
    Failure,
    Unknown,
}

impl PortableType {
    fn from_id(id: TypeNodeId, depth: usize) -> Result<Self, &'static str> {
        if depth > MAX_TYPE_DEPTH {
            return Err("type is nested too deeply to be encoded");
        }
        let conv = |t: TypeNodeId| Self::from_id(t, depth + 1);
        let boxed = |t: TypeNodeId| conv(t).map(Box::new);
        let name = |s: Symbol| s.as_str().to_string();
        Ok(match id.to_type() {
            Type::Primitive(p) => Self::Primitive(p),
            Type::Array(t) => Self::Array(boxed(t)?),
            Type::Tuple(ts) => Self::Tuple(ts.into_iter().map(conv).collect::<Result<_, _>>()?),
            Type::Record(fields) => Self::Record(
                fields
                    .into_iter()
                    .map(|f| conv(f.ty).map(|ty| (name(f.key), ty, f.has_default)))
                    .collect::<Result<_, _>>()?,
            ),
            Type::Function { arg, ret } => Self::Function(boxed(arg)?, boxed(ret)?),
            Type::Ref(t) => Self::Ref(boxed(t)?),
            Type::Code(t) => Self::Code(boxed(t)?),
            Type::Union(ts) => Self::Union(ts.into_iter().map(conv).collect::<Result<_, _>>()?),
            Type::UserSum { name: n, variants } => Self::UserSum(
                name(n),
                variants
                    .into_iter()
                    .map(|(v, ty)| ty.map(conv).transpose().map(|ty| (name(v), ty)))
                    .collect::<Result<_, _>>()?,
            ),
            Type::Boxed(t) => Self::Boxed(boxed(t)?),
            // Follow the same resolution rule as `TypeNodeId::word_size`.
            Type::Intermediate(cell) => {
                let resolved = {
                    let tv = cell.read().map_err(|_| "type variable is poisoned")?;
                    tv.parent.or_else(|| {
                        (!matches!(tv.bound.lower.to_type(), Type::Failure))
                            .then_some(tv.bound.lower)
                    })
                };
                resolved.map_or(Ok(Self::Unknown), conv)?
            }
            Type::TypeScheme(TypeSchemeId(i)) => Self::TypeScheme(i),
            Type::TypeAlias(s) => Self::TypeAlias(name(s)),
            Type::Any => Self::Any,
            Type::Failure => Self::Failure,
            Type::Unknown => Self::Unknown,
        })
    }

    fn into_id(self) -> TypeNodeId {
        let ids = |ts: Vec<Self>| ts.into_iter().map(Self::into_id).collect();
        match self {
            Self::Primitive(p) => Type::Primitive(p),
            Self::Array(t) => Type::Array(t.into_id()),
            Self::Tuple(ts) => Type::Tuple(ids(ts)),
            Self::Record(fields) => Type::Record(
                fields
                    .into_iter()
                    .map(|(key, ty, has_default)| {
                        RecordTypeField::new(key.to_symbol(), ty.into_id(), has_default)
                    })
                    .collect(),
            ),
            Self::Function(arg, ret) => Type::Function {
                arg: arg.into_id(),
                ret: ret.into_id(),
            },
            Self::Ref(t) => Type::Ref(t.into_id()),
            Self::Code(t) => Type::Code(t.into_id()),
            Self::Union(ts) => Type::Union(ids(ts)),
            Self::UserSum(name, variants) => Type::UserSum {
                name: name.to_symbol(),
                variants: variants
                    .into_iter()
                    .map(|(v, ty)| (v.to_symbol(), ty.map(Self::into_id)))
                    .collect(),
            },
            Self::Boxed(t) => Type::Boxed(t.into_id()),
            Self::TypeScheme(i) => Type::TypeScheme(TypeSchemeId(i)),
            Self::TypeAlias(s) => Type::TypeAlias(s.to_symbol()),
            Self::Any => Type::Any,
            Self::Failure => Type::Failure,
            Self::Unknown => Type::Unknown,
        }
        .into_id()
    }
}

/// `serde(with)` adapter for [`Program::type_table`].
pub(super) mod types {
    use super::*;

    pub fn serialize<S: Serializer>(ids: &[TypeNodeId], s: S) -> Result<S::Ok, S::Error> {
        ids.iter()
            .map(|id| PortableType::from_id(*id, 0))
            .collect::<Result<Vec<_>, _>>()
            .map_err(ser::Error::custom)?
            .serialize(s)
    }
    pub fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<Vec<TypeNodeId>, D::Error> {
        Vec::<PortableType>::deserialize(d)
            .map(|ts| ts.into_iter().map(PortableType::into_id).collect())
    }
}

/// `serde(with)` adapter for [`Program::ext_fun_table`].
pub(super) mod named_types {
    use super::*;

    pub fn serialize<S: Serializer>(fns: &[(String, TypeNodeId)], s: S) -> Result<S::Ok, S::Error> {
        fns.iter()
            .map(|(name, id)| PortableType::from_id(*id, 0).map(|ty| (name, ty)))
            .collect::<Result<Vec<_>, _>>()
            .map_err(ser::Error::custom)?
            .serialize(s)
    }
    pub fn deserialize<'de, D: Deserializer<'de>>(
        d: D,
    ) -> Result<Vec<(String, TypeNodeId)>, D::Error> {
        Vec::<(String, PortableType)>::deserialize(d).map(|fns| {
            fns.into_iter()
                .map(|(name, ty)| (name, ty.into_id()))
                .collect()
        })
    }
}

/// `serde(with)` adapter for the state skeleton of a function.
pub(super) mod skeleton {
    use super::*;

    pub fn serialize<S: Serializer>(
        skeleton: &StateTreeSkeleton<StateType>,
        s: S,
    ) -> Result<S::Ok, S::Error> {
        state_tree::codec::encode(skeleton).serialize(s)
    }
    pub fn deserialize<'de, D: Deserializer<'de>>(
        d: D,
    ) -> Result<StateTreeSkeleton<StateType>, D::Error> {
        state_tree::codec::decode(&Vec::<u8>::deserialize(d)?, StateType)
            .ok_or_else(|| de::Error::custom("malformed state skeleton"))
    }
}

/// `serde(with)` adapter for the 24bit integer used in state instructions.
pub(super) mod state_offset {
    use super::*;

    pub fn serialize<S: Serializer>(offset: &StateOffset, s: S) -> Result<S::Ok, S::Error> {
        u32::from(*offset).serialize(s)
    }
    pub fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<StateOffset, D::Error> {
        StateOffset::try_from(u32::deserialize(d)?)
            .map_err(|_| de::Error::custom("state offset exceeds 24bit"))
    }
}
