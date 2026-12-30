//! Serialization of types and macro calls for dynamic plugins.
//!
//! The host and a plugin have separate interners, so symbols and node ids of one
//! side mean nothing on the other side. Everything is therefore written
//! structurally, and interned again by the receiver.
//!
//! Code that the host passes to a macro is the exception. The plugin receives
//! only an opaque handle for it, which the macro can insert into its result but
//! not inspect.

use crate::ast::{Expr, Literal, RecordField};
use crate::interner::{ExprNodeId, ToSymbol, TypeNodeId};
use crate::interpreter::Value;
use crate::pattern::TypedId;
use crate::types::portable::PortableType;
use serde::{Deserialize, Serialize, de::DeserializeOwned};

/// Version of the serialized data, which starts each message.
///
/// The format is bincode 1 with its default options, and part of the
/// [plugin ABI](crate::plugin::loader::PLUGIN_ABI). [`FfiValue`], [`FfiExpr`] and
/// [`PortableType`] can only get new variants at the end. Any other change needs a new
/// version, and a new number of the plugin ABI.
pub const SCHEMA_VERSION: u32 = 1;

/// Expressions nested deeper than this are rejected instead of overflowing the stack.
const MAX_EXPR_DEPTH: usize = 256;

/// Code that the host passes to a macro in one call.
///
/// The index in this table is the handle of the code. On the side of the plugin,
/// the table contains placeholders in the plugin's own interner.
#[derive(Default)]
pub struct CodeHandles(Vec<ExprNodeId>);

impl CodeHandles {
    fn add(&mut self, code: ExprNodeId) -> FfiExpr {
        self.0.push(code);
        FfiExpr::Handle(self.0.len() - 1)
    }

    /// Compares keys, because `ExprNodeId` is equal for different nodes with the same content.
    fn find(&self, code: ExprNodeId) -> Option<FfiExpr> {
        self.0
            .iter()
            .position(|c| c.0 == code.0)
            .map(FfiExpr::Handle)
    }
}

/// Expressions that a macro of a dynamic plugin can return.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum FfiExpr {
    /// Code that was passed to the macro, as an index into [`CodeHandles`].
    Handle(usize),
    Unit,
    Float(f64),
    Int(i64),
    String(String),
    Now,
    SampleRate,
    Var(String),
    Apply(Box<FfiExpr>, Vec<FfiExpr>),
    Lambda(Vec<FfiParam>, Option<FfiType>, Box<FfiExpr>),
    Tuple(Vec<FfiExpr>),
    Record(Vec<(String, FfiExpr)>),
}

/// Parameter of [`FfiExpr::Lambda`].
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FfiParam {
    name: String,
    ty: FfiType,
}

/// Type in its structural form.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(transparent)]
pub struct FfiType(PortableType);

impl FfiType {
    fn from_id(ty: TypeNodeId) -> Result<Self, String> {
        PortableType::from_id(ty).map(Self).map_err(str::to_string)
    }

    fn into_id(self) -> TypeNodeId {
        self.0.into_id()
    }
}

impl FfiExpr {
    fn from_id(id: ExprNodeId, handles: &CodeHandles, depth: usize) -> Result<Self, String> {
        if let Some(handle) = handles.find(id) {
            return Ok(handle);
        }
        if depth > MAX_EXPR_DEPTH {
            return Err("The code returned by the macro is nested too deeply".to_string());
        }
        let conv = |e: ExprNodeId| Self::from_id(e, handles, depth + 1);
        let conv_all = |es: Vec<ExprNodeId>| es.into_iter().map(conv).collect::<Result<_, _>>();
        Ok(match id.to_expr() {
            Expr::Block(None) => Self::Unit,
            Expr::Block(Some(e)) | Expr::Paren(e) => conv(e)?,
            Expr::Literal(Literal::Float(n)) => Self::Float(
                n.as_str()
                    .parse()
                    .map_err(|_| format!("\"{n}\" is not a valid number"))?,
            ),
            Expr::Literal(Literal::Int(n)) => Self::Int(n),
            Expr::Literal(Literal::String(s)) => Self::String(s.to_string()),
            Expr::Literal(Literal::Now) => Self::Now,
            Expr::Literal(Literal::SampleRate) => Self::SampleRate,
            Expr::Var(name) => Self::Var(name.to_string()),
            Expr::Apply(f, args) => Self::Apply(Box::new(conv(f)?), conv_all(args)?),
            Expr::Lambda(params, ret, body) => Self::Lambda(
                params
                    .into_iter()
                    .map(|p| match p.default_value {
                        Some(_) => Err(format!(
                            "The parameter \"{}\" of a lambda returned by a macro cannot have a default value",
                            p.id
                        )),
                        None => Ok(FfiParam {
                            name: p.id.to_string(),
                            ty: FfiType::from_id(p.ty)?,
                        }),
                    })
                    .collect::<Result<_, _>>()?,
                ret.map(FfiType::from_id).transpose()?,
                Box::new(conv(body)?),
            ),
            Expr::Tuple(es) => Self::Tuple(conv_all(es)?),
            Expr::RecordLiteral(fields) => Self::Record(
                fields
                    .into_iter()
                    .map(|f| conv(f.expr).map(|e| (f.name.to_string(), e)))
                    .collect::<Result<_, _>>()?,
            ),
            other => {
                return Err(format!(
                    "Macros of dynamic plugins cannot return this expression: {other:?}"
                ));
            }
        })
    }

    fn into_id(self, handles: &CodeHandles) -> Result<ExprNodeId, String> {
        let conv = |e: Self| e.into_id(handles);
        let conv_all = |es: Vec<Self>| es.into_iter().map(conv).collect::<Result<_, _>>();
        let expr = match self {
            Self::Handle(i) => {
                return handles
                    .0
                    .get(i)
                    .copied()
                    .ok_or_else(|| format!("Unknown code handle {i}"));
            }
            Self::Unit => Expr::Block(None),
            Self::Float(n) => Expr::Literal(Literal::Float(n.to_string().to_symbol())),
            Self::Int(n) => Expr::Literal(Literal::Int(n)),
            Self::String(s) => Expr::Literal(Literal::String(s.to_symbol())),
            Self::Now => Expr::Literal(Literal::Now),
            Self::SampleRate => Expr::Literal(Literal::SampleRate),
            Self::Var(name) => Expr::Var(name.to_symbol()),
            Self::Apply(f, args) => Expr::Apply(conv(*f)?, conv_all(args)?),
            Self::Lambda(params, ret, body) => Expr::Lambda(
                params
                    .into_iter()
                    .map(|p| TypedId::new(p.name.to_symbol(), p.ty.into_id()))
                    .collect(),
                ret.map(FfiType::into_id),
                conv(*body)?,
            ),
            Self::Tuple(es) => Expr::Tuple(conv_all(es)?),
            Self::Record(fields) => Expr::RecordLiteral(
                fields
                    .into_iter()
                    .map(|(name, e)| {
                        conv(e).map(|expr| RecordField {
                            name: name.to_symbol(),
                            expr,
                        })
                    })
                    .collect::<Result<_, _>>()?,
            ),
        };
        Ok(expr.into_id_without_span())
    }
}

/// Counterpart of [`Value`] without references to the interner.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum FfiValue {
    ErrorV,
    Unit,
    Number(f64),
    String(String),
    Array(Vec<FfiValue>),
    Tuple(Vec<FfiValue>),
    Record(Vec<(String, FfiValue)>),
    Code(FfiExpr),
    TaggedUnion(u64, Box<FfiValue>),
    // Closures, fixpoints, external functions, stores and constructor functions
    // cannot be serialized.
}

impl FfiValue {
    /// `code` converts the contents of [`Value::Code`].
    fn from_value(
        value: &Value,
        code: &mut dyn FnMut(ExprNodeId) -> Result<FfiExpr, String>,
    ) -> Result<Self, String> {
        let unsupported = |name| Err(format!("{name} cannot be serialized across FFI boundaries"));
        Ok(match value {
            Value::ErrorV(_) => Self::ErrorV,
            Value::Unit => Self::Unit,
            Value::Number(n) => Self::Number(*n),
            Value::String(s) => Self::String(s.to_string()),
            Value::Array(vs) => Self::Array(
                vs.iter()
                    .map(|v| Self::from_value(v, code))
                    .collect::<Result<_, _>>()?,
            ),
            Value::Tuple(vs) => Self::Tuple(
                vs.iter()
                    .map(|v| Self::from_value(v, code))
                    .collect::<Result<_, _>>()?,
            ),
            Value::Record(fields) => Self::Record(
                fields
                    .iter()
                    .map(|(k, v)| Self::from_value(v, code).map(|v| (k.to_string(), v)))
                    .collect::<Result<_, _>>()?,
            ),
            Value::Code(e) => Self::Code(code(*e)?),
            Value::TaggedUnion(tag, v) => {
                Self::TaggedUnion(*tag, Box::new(Self::from_value(v, code)?))
            }
            Value::Closure(..) => return unsupported("Closures"),
            Value::Fixpoint(..) => return unsupported("Fixpoints"),
            Value::ExternalFn(_) => return unsupported("External functions"),
            Value::Store(_) => return unsupported("Mutable stores"),
            Value::ConstructorFn(..) => return unsupported("Constructor functions"),
        })
    }

    /// `code` converts the contents of [`FfiValue::Code`].
    fn into_value(
        self,
        code: &mut dyn FnMut(FfiExpr) -> Result<ExprNodeId, String>,
    ) -> Result<Value, String> {
        Ok(match self {
            Self::ErrorV | Self::Unit => Value::Unit, // Best effort
            Self::Number(n) => Value::Number(n),
            Self::String(s) => Value::String(s.to_symbol()),
            Self::Array(vs) => Value::Array(
                vs.into_iter()
                    .map(|v| v.into_value(code))
                    .collect::<Result<_, _>>()?,
            ),
            Self::Tuple(vs) => Value::Tuple(
                vs.into_iter()
                    .map(|v| v.into_value(code))
                    .collect::<Result<_, _>>()?,
            ),
            Self::Record(fields) => Value::Record(
                fields
                    .into_iter()
                    .map(|(k, v)| v.into_value(code).map(|v| (k.to_symbol(), v)))
                    .collect::<Result<_, _>>()?,
            ),
            Self::Code(e) => Value::Code(code(e)?),
            Self::TaggedUnion(tag, v) => Value::TaggedUnion(tag, Box::new(v.into_value(code)?)),
        })
    }
}

fn encode<T: Serialize>(data: &T) -> Result<Vec<u8>, String> {
    bincode::serialize(&(SCHEMA_VERSION, data)).map_err(|e| format!("Failed to serialize: {e}"))
}

fn decode<T: DeserializeOwned>(bytes: &[u8]) -> Result<T, String> {
    let failed = |e| format!("Failed to deserialize: {e}");
    // The version is read alone first, because the rest may not be readable.
    let version: u32 = bincode::deserialize(bytes).map_err(failed)?;
    if version != SCHEMA_VERSION {
        return Err(format!(
            "Unsupported version {version} of the plugin data (expected {SCHEMA_VERSION})"
        ));
    }
    bincode::deserialize::<(u32, T)>(bytes)
        .map(|(_, data)| data)
        .map_err(failed)
}

/// Serialize a type for the other side of the boundary.
pub fn serialize_type(ty: TypeNodeId) -> Result<Vec<u8>, String> {
    encode(&FfiType::from_id(ty)?)
}

/// Deserialize a type made by [`serialize_type`].
pub fn deserialize_type(bytes: &[u8]) -> Result<TypeNodeId, String> {
    decode::<FfiType>(bytes).map(FfiType::into_id)
}

/// Serialize the arguments of a macro call in the host.
///
/// The returned handles are needed to deserialize the result of the call.
/// Returns an error if the arguments contain closures, external functions or
/// other values that cannot be serialized.
pub fn serialize_macro_args(
    args: &[(Value, TypeNodeId)],
) -> Result<(Vec<u8>, CodeHandles), String> {
    let mut handles = CodeHandles::default();
    let args = args
        .iter()
        .map(|(value, ty)| {
            let value = FfiValue::from_value(value, &mut |code| Ok(handles.add(code)))?;
            Ok((value, FfiType::from_id(*ty)?))
        })
        .collect::<Result<Vec<_>, String>>()?;
    Ok((encode(&args)?, handles))
}

/// Deserialize the arguments of a macro call in the plugin.
///
/// The returned handles are needed to serialize the result of the call.
pub fn deserialize_macro_args(
    bytes: &[u8],
) -> Result<(Vec<(Value, TypeNodeId)>, CodeHandles), String> {
    let mut handles = CodeHandles::default();
    let args = decode::<Vec<(FfiValue, FfiType)>>(bytes)?
        .into_iter()
        .map(|(value, ty)| {
            let value = value.into_value(&mut |code| {
                let placeholder = Expr::Error.into_id_without_span();
                match (code, handles.add(placeholder)) {
                    (FfiExpr::Handle(i), FfiExpr::Handle(j)) if i == j => Ok(placeholder),
                    _ => Err("Code passed to a macro has to be a handle".to_string()),
                }
            })?;
            Ok((value, ty.into_id()))
        })
        .collect::<Result<_, String>>()?;
    Ok((args, handles))
}

/// Serialize the result of a macro call in the plugin.
///
/// Returns an error if the code contains expressions other than [`FfiExpr`].
pub fn serialize_value(value: &Value, handles: &CodeHandles) -> Result<Vec<u8>, String> {
    encode(&FfiValue::from_value(value, &mut |code| {
        FfiExpr::from_id(code, handles, 0)
    })?)
}

/// Deserialize the result of a macro call in the host.
pub fn deserialize_value(bytes: &[u8], handles: &CodeHandles) -> Result<Value, String> {
    decode::<FfiValue>(bytes)?.into_value(&mut |code| code.into_id(handles))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::{PType, RecordTypeField, Type};
    use crate::{function, numeric};

    fn roundtrip(value: &Value) -> Value {
        let handles = CodeHandles::default();
        let bytes = serialize_value(value, &handles).unwrap();
        deserialize_value(&bytes, &handles).unwrap()
    }

    fn roundtrip_code(expr: Expr) -> Expr {
        match roundtrip(&Value::Code(expr.into_id_without_span())) {
            Value::Code(code) => code.to_expr(),
            other => panic!("Expected code, got {other:?}"),
        }
    }

    fn var(name: &str) -> ExprNodeId {
        Expr::Var(name.to_symbol()).into_id_without_span()
    }

    #[test]
    fn test_roundtrip_values() {
        let value = Value::Record(vec![
            ("n".to_symbol(), Value::Number(42.5)),
            ("s".to_symbol(), Value::String("hello".to_symbol())),
            (
                "a".to_symbol(),
                Value::Array(vec![Value::Unit, Value::Tuple(vec![Value::Number(1.0)])]),
            ),
        ]);
        assert_eq!(format!("{:?}", roundtrip(&value)), format!("{value:?}"));
    }

    #[test]
    fn test_roundtrip_code() {
        let number = |n: &str| Expr::Literal(Literal::Float(n.to_symbol())).into_id_without_span();
        let lambda = Expr::Lambda(
            vec![TypedId::new("pos".to_symbol(), numeric!())],
            Some(numeric!()),
            Expr::Apply(var("__get_sampler"), vec![var("pos"), number("0.5")])
                .into_id_without_span(),
        )
        .into_id_without_span();
        let text = Expr::Literal(Literal::String("text".to_symbol())).into_id_without_span();
        let record = Expr::RecordLiteral(vec![
            RecordField {
                name: "player".to_symbol(),
                expr: lambda,
            },
            RecordField {
                name: "pair".to_symbol(),
                expr: Expr::Tuple(vec![text, number("-3")]).into_id_without_span(),
            },
        ]);
        assert_eq!(roundtrip_code(record.clone()), record);
    }

    #[test]
    fn test_roundtrip_type() {
        let ty = Type::Record(vec![
            RecordTypeField::new("length".to_symbol(), numeric!(), false),
            RecordTypeField::new(
                "player".to_symbol(),
                function!(vec![numeric!()], numeric!()),
                true,
            ),
        ])
        .into_id();
        let bytes = serialize_type(ty).unwrap();
        assert_eq!(deserialize_type(&bytes).unwrap(), ty);
    }

    /// Code passed to a macro is opaque in the plugin, and the same node in the result.
    #[test]
    fn test_code_handles() {
        let ty = Type::Primitive(PType::Numeric).into_id();
        let host_code = [
            Expr::BinOp(var("x"), (crate::ast::operators::Op::Sum, 0..0), var("y"))
                .into_id_without_span(),
            var("z"),
        ];
        let args = host_code.map(|code| (Value::Code(code), ty));
        let (bytes, host_handles) = serialize_macro_args(&args).unwrap();

        let (plugin_args, plugin_handles) = deserialize_macro_args(&bytes).unwrap();
        let plugin_code: Vec<_> = plugin_args
            .iter()
            .map(|(value, _)| match value {
                Value::Code(code) => *code,
                other => panic!("Expected code, got {other:?}"),
            })
            .collect();
        assert!(plugin_code.iter().all(|c| c.to_expr() == Expr::Error));

        // The macro swaps its arguments.
        let result = Value::Code(
            Expr::Apply(var("f"), vec![plugin_code[1], plugin_code[0]]).into_id_without_span(),
        );
        let bytes = serialize_value(&result, &plugin_handles).unwrap();
        let Value::Code(code) = deserialize_value(&bytes, &host_handles).unwrap() else {
            panic!("Expected code");
        };
        let Expr::Apply(_, args) = code.to_expr() else {
            panic!("Expected a call");
        };
        assert!(args[0].0 == host_code[1].0 && args[1].0 == host_code[0].0);

        // Handles are only valid for the call that they were made for.
        assert!(serialize_value(&result, &CodeHandles::default()).is_err());
        assert!(deserialize_value(&bytes, &CodeHandles::default()).is_err());
    }

    #[test]
    fn test_unsupported_data_fails() {
        use crate::utils::environment::Environment;

        let handles = CodeHandles::default();
        let closure = Value::Closure(var("x"), vec![], Environment::new());
        let err = serialize_value(&closure, &handles).unwrap_err();
        assert!(err.contains("Closures"));

        let escape = Expr::Escape(var("x")).into_id_without_span();
        assert!(serialize_value(&Value::Code(escape), &handles).is_err());
    }

    #[test]
    fn test_other_schema_version_fails() {
        let bytes = bincode::serialize(&(SCHEMA_VERSION + 1, FfiValue::Unit)).unwrap();
        let err = deserialize_value(&bytes, &CodeHandles::default()).unwrap_err();
        assert!(err.contains("version"));
    }

    /// The format is part of the plugin ABI. If this fails, the change breaks existing
    /// plugins. See [`SCHEMA_VERSION`].
    #[test]
    fn test_format_is_frozen() {
        fn hex(data: &impl Serialize) -> String {
            let bytes = encode(data).unwrap();
            bytes.iter().map(|b| format!("{b:02x}")).collect()
        }
        let text = |s: &str| s.to_string();
        let unit = || Box::new(PortableType::Primitive(PType::Unit));

        let types = vec![
            PortableType::Primitive(PType::Unit),
            PortableType::Primitive(PType::Int),
            PortableType::Primitive(PType::Numeric),
            PortableType::Primitive(PType::String),
            PortableType::Array(unit()),
            PortableType::Tuple(vec![*unit()]),
            PortableType::Record(vec![(text("k"), *unit(), true)]),
            PortableType::Function(unit(), unit()),
            PortableType::Ref(unit()),
            PortableType::Code(unit()),
            PortableType::Union(vec![*unit()]),
            PortableType::UserSum(
                text("S"),
                vec![(text("A"), None), (text("B"), Some(*unit()))],
            ),
            PortableType::Boxed(unit()),
            PortableType::TypeScheme(1),
            PortableType::TypeAlias(text("T")),
            PortableType::Any,
            PortableType::Failure,
            PortableType::Unknown,
        ];
        assert_eq!(
            hex(&types),
            "\
             010000001200000000000000000000000000000000000000010000000000000002000000\
             000000000300000001000000000000000000000002000000010000000000000000000000\
             0000000003000000010000000000000001000000000000006b0000000000000000010400\
             000000000000000000000000000000000000050000000000000000000000060000000000\
             000000000000070000000100000000000000000000000000000008000000010000000000\
             000053020000000000000001000000000000004100010000000000000042010000000000\
             0000000900000000000000000000000a00000001000000000000000b0000000100000000\
             000000540c0000000d0000000e000000"
        );

        let param = FfiParam {
            name: text("p"),
            ty: FfiType(*unit()),
        };
        let exprs = vec![
            FfiExpr::Handle(1),
            FfiExpr::Unit,
            FfiExpr::Float(0.5),
            FfiExpr::Int(-1),
            FfiExpr::String(text("s")),
            FfiExpr::Now,
            FfiExpr::SampleRate,
            FfiExpr::Var(text("v")),
            FfiExpr::Apply(Box::new(FfiExpr::Unit), vec![FfiExpr::Unit]),
            FfiExpr::Lambda(vec![param], Some(FfiType(*unit())), Box::new(FfiExpr::Unit)),
            FfiExpr::Tuple(vec![FfiExpr::Unit]),
            FfiExpr::Record(vec![(text("k"), FfiExpr::Unit)]),
        ];
        assert_eq!(
            hex(&exprs),
            "\
             010000000c00000000000000000000000100000000000000010000000200000000000000\
             0000e03f03000000ffffffffffffffff0400000001000000000000007305000000060000\
             000700000001000000000000007608000000010000000100000000000000010000000900\
             000001000000000000000100000000000000700000000000000000010000000000000000\
             010000000a0000000100000000000000010000000b000000010000000000000001000000\
             000000006b01000000"
        );

        let values = vec![
            FfiValue::ErrorV,
            FfiValue::Unit,
            FfiValue::Number(0.5),
            FfiValue::String(text("s")),
            FfiValue::Array(vec![FfiValue::Unit]),
            FfiValue::Tuple(vec![FfiValue::Unit]),
            FfiValue::Record(vec![(text("k"), FfiValue::Unit)]),
            FfiValue::Code(FfiExpr::Unit),
            FfiValue::TaggedUnion(1, Box::new(FfiValue::Unit)),
        ];
        assert_eq!(
            hex(&values),
            "\
             010000000900000000000000000000000100000002000000000000000000e03f03000000\
             010000000000000073040000000100000000000000010000000500000001000000000000\
             000100000006000000010000000000000001000000000000006b01000000070000000100\
             000008000000010000000000000001000000"
        );
    }
}
