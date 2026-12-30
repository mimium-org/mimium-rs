//! Binary encoding of a compiled [`Program`], so that it can be compiled in one
//! process or WebAssembly instance and executed in another one.
//!
//! [`TypeNodeId`] and [`Symbol`](crate::interner::Symbol) are keys of the session-global interner and have no
//! meaning outside of the instance that created them. They are written structurally
//! and interned again on decoding.

use serde::{Deserialize, Deserializer, Serialize, Serializer, de, ser};
use state_tree::tree::StateTreeSkeleton;

use super::{Program, bytecode::StateOffset};
use crate::interner::TypeNodeId;
use crate::mir::StateType;
use crate::types::portable::PortableType;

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

/// `serde(with)` adapter for [`Program::type_table`].
pub(super) mod types {
    use super::*;

    pub fn serialize<S: Serializer>(ids: &[TypeNodeId], s: S) -> Result<S::Ok, S::Error> {
        ids.iter()
            .map(|id| PortableType::from_id(*id))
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
            .map(|(name, id)| PortableType::from_id(*id).map(|ty| (name, ty)))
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
