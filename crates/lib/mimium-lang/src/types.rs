use std::{
    fmt,
    sync::{Arc, RwLock},
};

use serde::{Deserialize, Serialize};

use crate::{
    format_vec,
    interner::{Symbol, TypeNodeId, with_session_globals},
    pattern::TypedId,
    utils::metadata::Location,
};

/// Basic types that are not boxed.
/// They should be splitted semantically as the type of `feed x.e`cannot take function type.
///
/// The order of the variants is part of the plugin ABI (see [`portable`]).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum PType {
    Unit,
    Int,
    Numeric,
    String,
}

#[derive(Default, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct IntermediateId(pub u64);

#[derive(Clone, Debug, PartialEq)]
pub struct TypeBound {
    pub lower: TypeNodeId,
    pub upper: TypeNodeId,
}
impl Default for TypeBound {
    fn default() -> Self {
        Self {
            lower: Type::Failure.into_id(),
            upper: Type::Any.into_id(),
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct TypeVar {
    pub parent: Option<TypeNodeId>,
    pub var: IntermediateId,
    pub level: u64,
    pub bound: TypeBound,
}
impl TypeVar {
    pub fn new(var: IntermediateId, level: u64) -> Self {
        Self {
            parent: None,
            var,
            level,
            bound: TypeBound::default(),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct RecordTypeField {
    pub key: Symbol,
    pub ty: TypeNodeId,
    pub has_default: bool,
}
impl RecordTypeField {
    pub fn new(key: Symbol, ty: TypeNodeId, has_default: bool) -> Self {
        Self {
            key,
            ty,
            has_default,
        }
    }
}
impl From<TypedId> for RecordTypeField {
    fn from(value: TypedId) -> Self {
        Self {
            key: value.id,
            ty: value.ty,
            has_default: value.default_value.is_some(),
        }
    }
}
#[derive(Default, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct TypeSchemeId(pub u64);

#[derive(Clone, Debug)]
pub enum Type {
    Primitive(PType),
    //aggregate types
    Array(TypeNodeId),
    Tuple(Vec<TypeNodeId>),
    Record(Vec<RecordTypeField>),
    ///Function that takes some type and return some type
    ///If the function takes multiple arguments, the arguments becomes record type.
    Function {
        arg: TypeNodeId,
        ret: TypeNodeId,
    },
    Ref(TypeNodeId),
    //(experimental) code-type for multi-stage computation that will be evaluated on the next stage
    Code(TypeNodeId),
    /// Union (sum) type: A | B | C
    Union(Vec<TypeNodeId>),
    /// User-defined sum type with named variants: type Name = A | B | C
    /// Each variant is (name, optional payload type)
    UserSum {
        name: Symbol,
        variants: Vec<(Symbol, Option<TypeNodeId>)>,
    },
    /// Heap-allocated boxed type for recursive data structures.
    /// Introduced by `type rec` declarations to wrap self-references.
    /// At runtime, represented as a single HeapIdx word.
    Boxed(TypeNodeId),
    Intermediate(Arc<RwLock<TypeVar>>),
    TypeScheme(TypeSchemeId),
    /// Type alias or type name reference that needs to be resolved during type inference
    TypeAlias(Symbol),
    /// Any type is the top level, it can be unified with anything.
    Any,
    /// Failure type: it is bottom type that can be unified to any type and return bottom type.
    Failure,
    Unknown,
}
impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Type::Intermediate(a), Type::Intermediate(b)) => {
                let a = a.read().unwrap();
                let b = b.read().unwrap();
                a.var == b.var
            }
            (Type::Primitive(a), Type::Primitive(b)) => a == b,
            (Type::Array(a), Type::Array(b)) => a == b,
            (Type::Tuple(a), Type::Tuple(b)) => a == b,
            (Type::Record(a), Type::Record(b)) => a == b,
            (Type::Function { arg: a1, ret: a2 }, Type::Function { arg: b1, ret: b2 }) => {
                a1 == b1 && a2 == b2
            }
            (Type::Ref(a), Type::Ref(b)) => a == b,
            (Type::Code(a), Type::Code(b)) => a == b,
            (Type::Union(a), Type::Union(b)) => a == b,
            (
                Type::UserSum {
                    name: n1,
                    variants: v1,
                },
                Type::UserSum {
                    name: n2,
                    variants: v2,
                },
            ) => n1 == n2 && v1 == v2,
            (Type::Boxed(a), Type::Boxed(b)) => a == b,
            (Type::TypeScheme(a), Type::TypeScheme(b)) => a == b,
            (Type::TypeAlias(a), Type::TypeAlias(b)) => a == b,
            (Type::Any, Type::Any) => true,
            (Type::Failure, Type::Failure) => true,
            (Type::Unknown, Type::Unknown) => true,
            _ => false,
        }
    }
}

// currently, this refers to the number of registers
pub type TypeSize = u16;

impl Type {
    // check if contains any function type in its member.
    // if no functions are contained, it means that the value can be placed in linear memory.
    pub fn contains_function(&self) -> bool {
        match self {
            Type::Function { arg: _, ret: _ } => true,
            Type::Tuple(t) => t.iter().any(|t| t.to_type().contains_function()),
            Type::Record(t) => t
                .iter()
                .any(|RecordTypeField { ty, .. }| ty.to_type().contains_function()),
            Type::Union(t) => t.iter().any(|t| t.to_type().contains_function()),
            Type::Boxed(t) => t.to_type().contains_function(),
            // TypeAlias may resolve to a function type, so conservatively
            // return true to ensure proper refcount management.
            Type::TypeAlias(_) => true,
            _ => false,
        }
    }
    // check if contains any boxed type in its member.
    // Boxed types need reference counting (clone/release)
    pub fn contains_boxed(&self) -> bool {
        match self {
            Type::Boxed(_) => true,
            Type::Tuple(t) => t.iter().any(|t| t.to_type().contains_boxed()),
            Type::Record(t) => t
                .iter()
                .any(|RecordTypeField { ty, .. }| ty.to_type().contains_boxed()),
            Type::Union(t) => t.iter().any(|t| t.to_type().contains_boxed()),
            Type::UserSum { .. } => {
                // UserSum types defined with 'type rec' always contain Boxed references
                // for recursive self-references. Since we can't distinguish recursive
                // from non-recursive UserSum at this level, we conservatively return true.
                // This ensures proper reference counting for all variant types.
                true
            }
            // TypeAlias may resolve to a boxed or UserSum type, so conservatively
            // return true to ensure proper refcount management.
            Type::TypeAlias(_) => true,
            _ => false,
        }
    }
    pub fn is_function(&self) -> bool {
        matches!(self, Type::Function { arg: _, ret: _ })
    }
    pub fn contains_code(&self) -> bool {
        match self {
            Type::Code(_) => true,
            Type::Array(t) => t.to_type().contains_code(),
            Type::Tuple(t) => t.iter().any(|t| t.to_type().contains_code()),
            Type::Record(t) => t
                .iter()
                .any(|RecordTypeField { ty, .. }| ty.to_type().contains_code()),
            Type::Function { arg, ret } => {
                arg.to_type().contains_code() || ret.to_type().contains_code()
            }
            Type::Ref(t) => t.to_type().contains_code(),
            Type::Union(t) => t.iter().any(|t| t.to_type().contains_code()),
            Type::Boxed(t) => t.to_type().contains_code(),
            _ => false,
        }
    }

    pub fn contains_type_scheme(&self) -> bool {
        match self {
            Type::TypeScheme(_) => true,
            Type::Array(t) => t.to_type().contains_type_scheme(),
            Type::Tuple(t) => t.iter().any(|t| t.to_type().contains_type_scheme()),
            Type::Record(t) => t
                .iter()
                .any(|RecordTypeField { ty, .. }| ty.to_type().contains_type_scheme()),
            Type::Function { arg, ret } => {
                arg.to_type().contains_type_scheme() || ret.to_type().contains_type_scheme()
            }
            Type::Ref(t) => t.to_type().contains_type_scheme(),
            Type::Code(t) => t.to_type().contains_type_scheme(),
            Type::Union(t) => t.iter().any(|t| t.to_type().contains_type_scheme()),
            Type::Boxed(t) => t.to_type().contains_type_scheme(),
            _ => false,
        }
    }

    /// Returns `true` when the type still contains unresolved components
    /// (`Unknown`, `TypeScheme`, or unresolved `Intermediate`) that prevent
    /// concrete monomorphization.
    pub fn contains_unresolved(&self) -> bool {
        match self {
            Type::Unknown | Type::TypeScheme(_) => true,
            Type::Intermediate(cell) => {
                let tv = cell.read().unwrap();
                let fallback =
                    (!matches!(tv.bound.lower.to_type(), Type::Failure)).then_some(tv.bound.lower);
                tv.parent
                    .or(fallback)
                    .is_none_or(|resolved| resolved.to_type().contains_unresolved())
            }
            Type::Array(t) | Type::Ref(t) | Type::Code(t) | Type::Boxed(t) => {
                t.to_type().contains_unresolved()
            }
            Type::Tuple(t) => t.iter().any(|t| t.to_type().contains_unresolved()),
            Type::Record(t) => t
                .iter()
                .any(|RecordTypeField { ty, .. }| ty.to_type().contains_unresolved()),
            Type::Function { arg, ret } => {
                arg.to_type().contains_unresolved() || ret.to_type().contains_unresolved()
            }
            Type::Union(t) => t.iter().any(|t| t.to_type().contains_unresolved()),
            _ => false,
        }
    }

    pub fn is_intermediate(&self) -> Option<Arc<RwLock<TypeVar>>> {
        match self {
            Type::Intermediate(tvar) => Some(tvar.clone()),
            _ => None,
        }
    }

    pub fn get_as_tuple(&self) -> Option<Vec<TypeNodeId>> {
        match self {
            Type::Tuple(types) => Some(types.to_vec()),
            Type::Record(fields) => Some(
                fields
                    .iter()
                    .map(|RecordTypeField { ty, .. }| *ty)
                    .collect::<Vec<_>>(),
            ),
            _ => None,
        }
    }
    pub fn can_be_unpacked(&self) -> bool {
        matches!(self, Type::Tuple(_) | Type::Record(_))
    }

    fn is_iochannel_scalar(&self) -> bool {
        match self {
            Type::Primitive(PType::Numeric) | Type::Unknown => true,
            Type::Intermediate(cell) => {
                let parent = cell.read().unwrap().parent;
                parent.is_none_or(|resolved| resolved.to_type().is_iochannel_scalar())
            }
            _ => false,
        }
    }

    pub fn get_iochannel_count(&self) -> Option<u32> {
        match self {
            Type::Tuple(ts) => {
                if ts.iter().all(|t| t.to_type().is_iochannel_scalar()) {
                    Some(ts.len() as _)
                } else {
                    None
                }
            }
            Type::Record(kvs) => {
                if kvs
                    .iter()
                    .all(|RecordTypeField { ty, .. }| ty.to_type().is_iochannel_scalar())
                {
                    Some(kvs.len() as _)
                } else {
                    None
                }
            }
            t if t.is_iochannel_scalar() => Some(1),
            Type::Primitive(PType::Unit) => Some(0),
            _ => None,
        }
    }
    pub fn into_id(self) -> TypeNodeId {
        with_session_globals(|session_globals| session_globals.store_type(self))
    }

    pub fn into_id_with_location(self, loc: Location) -> TypeNodeId {
        with_session_globals(|session_globals| session_globals.store_type_with_location(self, loc))
    }

    pub fn to_string_for_error(&self) -> String {
        match self {
            Type::Array(a) => {
                format!("[{}, ...]", a.to_type().to_string_for_error())
            }
            Type::Tuple(v) => {
                let vf = format_vec!(
                    v.iter()
                        .map(|x| x.to_type().to_string_for_error())
                        .collect::<Vec<_>>(),
                    ","
                );
                format!("({vf})")
            }
            Type::Record(v) => {
                let vf = format_vec!(
                    v.iter()
                        .map(|RecordTypeField { key, ty, .. }| format!(
                            "{}: {}",
                            key.as_str(),
                            ty.to_type().to_string_for_error()
                        ))
                        .collect::<Vec<_>>(),
                    ","
                );
                format!("({vf})")
            }
            Type::Function { arg, ret } => {
                format!(
                    "({})->{}",
                    arg.to_type().to_string_for_error(),
                    ret.to_type().to_string_for_error()
                )
            }
            Type::Ref(x) => format!("&{}", x.to_type().to_string_for_error()),
            Type::Boxed(x) => format!("boxed({})", x.to_type().to_string_for_error()),
            Type::Code(c) => format!("`({})", c.to_type().to_string_for_error()),
            Type::Intermediate(cell) => {
                let tv = cell.read().unwrap();
                match tv.parent {
                    Some(parent) => parent.to_type().to_string_for_error(),
                    None => format!("unresolved type variable ?{}", tv.var.0),
                }
            }
            // if no special treatment is needed, forward to the Display implementation
            x => x.to_string(),
        }
    }

    /// Generate a mangled name for monomorphization.
    /// This creates a unique string representation of the type that can be used
    /// to create specialized function names.
    pub fn to_mangled_string(&self) -> String {
        match self {
            Type::Primitive(p) => match p {
                PType::Unit => "unit".to_string(),
                PType::Int => "int".to_string(),
                PType::Numeric => "num".to_string(),
                PType::String => "str".to_string(),
            },
            Type::Array(a) => {
                format!("arr_{}", a.to_type().to_mangled_string())
            }
            Type::Tuple(v) => {
                let mangled_types = v
                    .iter()
                    .map(|x| x.to_type().to_mangled_string())
                    .collect::<Vec<_>>()
                    .join("_");
                format!("tup_{mangled_types}")
            }
            Type::Record(v) => {
                let mangled_fields = v
                    .iter()
                    .map(|RecordTypeField { key, ty, .. }| {
                        format!("{}_{}", key.as_str(), ty.to_type().to_mangled_string())
                    })
                    .collect::<Vec<_>>()
                    .join("_");
                format!("rec_{mangled_fields}")
            }
            Type::Function { arg, ret } => {
                format!(
                    "fn_{}_{}",
                    arg.to_type().to_mangled_string(),
                    ret.to_type().to_mangled_string()
                )
            }
            Type::Ref(x) => format!("ref_{}", x.to_type().to_mangled_string()),
            Type::Boxed(x) => format!("boxed_{}", x.to_type().to_mangled_string()),
            Type::Code(c) => format!("code_{}", c.to_type().to_mangled_string()),
            Type::Intermediate(tvar) => {
                let tv = tvar.read().unwrap();
                tv.parent
                    .map(|p| p.to_type().to_mangled_string())
                    .unwrap_or_else(|| format!("ivar_{}", tv.var.0))
            }
            Type::TypeScheme(id) => format!("scheme_{}", id.0),
            Type::TypeAlias(name) => format!("alias_{}", name.as_str()),
            Type::Union(v) => {
                let mangled_types = v
                    .iter()
                    .map(|x| x.to_type().to_mangled_string())
                    .collect::<Vec<_>>()
                    .join("_");
                format!("union_{}", mangled_types)
            }
            Type::UserSum { name, variants } => {
                let variant_str = variants
                    .iter()
                    .map(|(s, _)| s.as_str())
                    .collect::<Vec<_>>()
                    .join("_");
                format!("{}_{}", name.as_str(), variant_str)
            }
            Type::Any => "any".to_string(),
            Type::Failure => "fail".to_string(),
            Type::Unknown => "unknown".to_string(),
        }
    }
}

impl TypeNodeId {
    pub fn get_root(&self) -> TypeNodeId {
        match self.to_type() {
            Type::Intermediate(cell) => {
                let tv = cell.read().unwrap();
                tv.parent.map_or(*self, |t| t.get_root())
            }
            _ => *self,
        }
    }

    /// Generate a mangled string for this type, useful for monomorphization.
    pub fn to_mangled_string(&self) -> String {
        self.to_type().to_mangled_string()
    }

    pub fn apply_fn<F>(&self, mut closure: F) -> Self
    where
        F: FnMut(Self) -> Self,
    {
        let apply_scalar = |a: Self, c: &mut F| -> Self { c(a) };
        let apply_vec = |v: &[Self], c: &mut F| -> Vec<Self> { v.iter().map(|a| c(*a)).collect() };
        let result = match self.to_type() {
            Type::Array(a) => Type::Array(apply_scalar(a, &mut closure)),
            Type::Tuple(v) => Type::Tuple(apply_vec(&v, &mut closure)),
            Type::Record(s) => Type::Record(
                s.iter()
                    .map(
                        |RecordTypeField {
                             key,
                             ty,
                             has_default,
                         }| {
                            RecordTypeField::new(
                                *key,
                                apply_scalar(*ty, &mut closure),
                                *has_default,
                            )
                        },
                    )
                    .collect(),
            ),
            Type::Function { arg, ret } => Type::Function {
                arg: apply_scalar(arg, &mut closure),
                ret: apply_scalar(ret, &mut closure),
            },
            Type::Ref(x) => Type::Ref(apply_scalar(x, &mut closure)),
            Type::Boxed(x) => Type::Boxed(apply_scalar(x, &mut closure)),
            Type::Code(c) => Type::Code(apply_scalar(c, &mut closure)),
            Type::Intermediate(id) => Type::Intermediate(id.clone()),
            _ => self.to_type(),
        };

        result.into_id()
    }

    pub fn fold<F, R>(&self, _closure: F) -> R
    where
        F: Fn(Self, Self) -> R,
    {
        todo!()
    }

    /// Calculate the size in words (u64) required to store a value of this type.
    /// This is used for stack allocation and register management.
    ///
    /// - Primitives (except Unit): 1 word
    /// - Unit: 0 words
    /// - Arrays/Functions/Refs/Boxed: 1 word (pointer)
    /// - Tuples/Records: sum of element sizes
    /// - Union/UserSum: 1 word (tag) + max variant size
    pub fn word_size(&self) -> TypeSize {
        match self.to_type() {
            Type::Primitive(PType::Unit) => 0,
            Type::Primitive(PType::String) => 1,
            Type::Primitive(_) => 1,
            Type::Array(_) => 1, // pointer to array storage
            Type::Tuple(types) => types.iter().map(|t| t.word_size()).sum(),
            Type::Record(types) => types
                .iter()
                .map(|RecordTypeField { ty, .. }| ty.word_size())
                .sum(),
            Type::Function { .. } => 1,
            Type::Ref(_) => 1,
            Type::Boxed(_) => 1, // heap-allocated: single HeapIdx word
            Type::Code(_) => 1,
            Type::Union(variants) => {
                // Tagged union: 1 word for tag + max size of any variant
                let max_variant_size = variants.iter().map(|v| v.word_size()).max().unwrap_or(0);
                1 + max_variant_size
            }
            Type::UserSum { variants, .. } => {
                // Tagged UserSum: 1 word for tag + max size of any variant payload
                let max_variant_size = variants
                    .iter()
                    .filter_map(|(_, payload_ty)| *payload_ty)
                    .map(|t| t.word_size())
                    .max()
                    .unwrap_or(0);
                1 + max_variant_size
            }
            Type::Intermediate(cell) => {
                let tv = cell.read().unwrap();
                tv.parent
                    .or_else(|| {
                        (!matches!(tv.bound.lower.to_type(), Type::Failure))
                            .then_some(tv.bound.lower)
                    })
                    .map_or(1, |resolved| resolved.word_size())
            }
            _ => 1, // fallback for intermediate types
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::{Arc, RwLock};

    #[test]
    fn resolved_intermediate_is_not_unresolved() {
        let resolved = Type::Tuple(vec![
            Type::Primitive(PType::Numeric).into_id(),
            Type::Primitive(PType::Numeric).into_id(),
        ])
        .into_id();
        let mut tvar = TypeVar::new(IntermediateId(1), 0);
        tvar.parent = Some(resolved);
        let intermediate = Type::Intermediate(Arc::new(RwLock::new(tvar))).into_id();

        assert!(!intermediate.to_type().contains_unresolved());
        assert_eq!(intermediate.word_size(), 2);
    }
}

impl fmt::Display for PType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            PType::Unit => write!(f, "()"),
            PType::Int => write!(f, "int"),
            PType::Numeric => write!(f, "number"),
            PType::String => write!(f, "string"),
        }
    }
}
impl fmt::Display for TypeVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "?{}[{}]{}",
            self.var.0,
            self.level,
            self.parent
                .map_or_else(|| "".to_string(), |t| format!(":{}", t.to_type()))
        )
    }
}
impl fmt::Display for RecordTypeField {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let def = if self.has_default { "(default)" } else { "" };
        write!(f, "{}:{}{def}", self.key, self.ty.to_type())
    }
}
impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Type::Primitive(p) => write!(f, "{p}"),
            Type::Array(a) => write!(f, "[{}]", a.to_type()),
            Type::Tuple(v) => {
                let vf = format_vec!(
                    v.iter().map(|x| x.to_type().clone()).collect::<Vec<_>>(),
                    ","
                );
                write!(f, "({vf})")
            }
            Type::Record(v) => {
                write!(f, "{{{}}}", format_vec!(v, ", "))
            }
            Type::Function { arg, ret } => {
                write!(f, "({})->{}", arg.to_type(), ret.to_type())
            }
            Type::Ref(x) => write!(f, "&{}", x.to_type()),
            Type::Boxed(x) => write!(f, "boxed({})", x.to_type()),

            Type::Code(c) => write!(f, "<{}>", c.to_type()),
            Type::Union(v) => {
                let vf = format_vec!(
                    v.iter().map(|x| x.to_type().clone()).collect::<Vec<_>>(),
                    " | "
                );
                write!(f, "{vf}")
            }
            Type::UserSum { name, variants } => {
                let variant_str = variants
                    .iter()
                    .map(|(s, _)| s.as_str())
                    .collect::<Vec<_>>()
                    .join(" | ");
                write!(f, "{} = {}", name.as_str(), variant_str)
            }
            Type::Intermediate(id) => {
                write!(f, "{}", id.read().unwrap())
            }
            Type::TypeScheme(id) => {
                write!(f, "g({})", id.0)
            }
            Type::TypeAlias(name) => write!(f, "{}", name.as_str()),
            Type::Any => write!(f, "any"),
            Type::Failure => write!(f, "!"),
            Type::Unknown => write!(f, "unknown"),
        }
    }
}

pub mod builder;
pub(crate) mod portable;
mod serde_impl;

// #[cfg(test)]
// mod type_test {
//     use super::*;
// #[test]

// }
