//! Structural representation of types, which is valid outside of the session that
//! created them.

use serde::{Deserialize, Serialize};

use super::{PType, RecordTypeField, Type, TypeSchemeId};
use crate::interner::{Symbol, ToSymbol, TypeNodeId};

/// Types nested deeper than this are regarded as cyclic and rejected.
const MAX_TYPE_DEPTH: usize = 256;

/// Session-independent counterpart of [`Type`].
///
/// Dynamic plugins exchange types in this form, so it can only get new variants at the end,
/// and so can [`PType`]. See [`SCHEMA_VERSION`](crate::runtime::ffi_serde::SCHEMA_VERSION).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) enum PortableType {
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
    pub(crate) fn from_id(id: TypeNodeId) -> Result<Self, &'static str> {
        Self::from_id_rec(id, 0)
    }

    fn from_id_rec(id: TypeNodeId, depth: usize) -> Result<Self, &'static str> {
        if depth > MAX_TYPE_DEPTH {
            return Err("type is nested too deeply to be encoded");
        }
        let conv = |t: TypeNodeId| Self::from_id_rec(t, depth + 1);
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

    pub(crate) fn into_id(self) -> TypeNodeId {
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
