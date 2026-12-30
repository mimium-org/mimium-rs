//! Definition of the serialized format that does not depend on the serializer.
//!
//! The format is part of the plugin ABI. The functions here write it field by field, and
//! the tests compare the result with the serializer. If a test fails, the change breaks
//! existing plugins. See [`SCHEMA_VERSION`].
//!
//! For a new variant at the end of an enum, add its tag here and a value to the samples.

use super::*;
use crate::types::PType;

/// Bytes of a message. All numbers are little-endian.
struct Message(Vec<u8>);

impl Message {
    fn new() -> Self {
        const VERSION: u32 = 1;
        let mut message = Self(Vec::new());
        message.u32(VERSION);
        message
    }

    fn u32(&mut self, n: u32) {
        self.0.extend(n.to_le_bytes());
    }

    fn u64(&mut self, n: u64) {
        self.0.extend(n.to_le_bytes());
    }

    fn i64(&mut self, n: i64) {
        self.0.extend(n.to_le_bytes());
    }

    fn f64(&mut self, n: f64) {
        self.0.extend(n.to_le_bytes());
    }

    fn bool(&mut self, b: bool) {
        self.0.push(b.into());
    }

    /// Selects the variant of an enum.
    fn tag(&mut self, tag: u32) {
        self.u32(tag);
    }

    /// UTF-8 text after its length in bytes.
    fn text(&mut self, s: &str) {
        self.u64(s.len() as u64);
        self.0.extend(s.as_bytes());
    }

    /// The items after their number.
    fn list<T>(&mut self, items: &[T], write: impl Fn(&mut Self, &T)) {
        self.u64(items.len() as u64);
        items.iter().for_each(|item| write(self, item));
    }

    /// One byte that tells whether the item follows.
    fn option<T>(&mut self, item: &Option<T>, write: impl Fn(&mut Self, &T)) {
        self.0.push(item.is_some().into());
        item.iter().for_each(|item| write(self, item));
    }

    fn primitive(&mut self, ty: &PType) {
        self.tag(match ty {
            PType::Unit => 0,
            PType::Int => 1,
            PType::Numeric => 2,
            PType::String => 3,
        });
    }

    fn ty(&mut self, ty: &PortableType) {
        match ty {
            PortableType::Primitive(p) => {
                self.tag(0);
                self.primitive(p);
            }
            PortableType::Array(item) => {
                self.tag(1);
                self.ty(item);
            }
            PortableType::Tuple(items) => {
                self.tag(2);
                self.list(items, Self::ty);
            }
            PortableType::Record(fields) => {
                self.tag(3);
                self.list(fields, |m, (name, ty, has_default)| {
                    m.text(name);
                    m.ty(ty);
                    m.bool(*has_default);
                });
            }
            PortableType::Function(arg, ret) => {
                self.tag(4);
                self.ty(arg);
                self.ty(ret);
            }
            PortableType::Ref(target) => {
                self.tag(5);
                self.ty(target);
            }
            PortableType::Code(result) => {
                self.tag(6);
                self.ty(result);
            }
            PortableType::Union(items) => {
                self.tag(7);
                self.list(items, Self::ty);
            }
            PortableType::UserSum(name, variants) => {
                self.tag(8);
                self.text(name);
                self.list(variants, |m, (name, payload)| {
                    m.text(name);
                    m.option(payload, Self::ty);
                });
            }
            PortableType::Boxed(content) => {
                self.tag(9);
                self.ty(content);
            }
            PortableType::TypeScheme(id) => {
                self.tag(10);
                self.u64(*id);
            }
            PortableType::TypeAlias(name) => {
                self.tag(11);
                self.text(name);
            }
            PortableType::Any => self.tag(12),
            PortableType::Failure => self.tag(13),
            PortableType::Unknown => self.tag(14),
        }
    }

    fn expr(&mut self, expr: &FfiExpr) {
        match expr {
            FfiExpr::Handle(index) => {
                self.tag(0);
                self.u64(*index as u64);
            }
            FfiExpr::Unit => self.tag(1),
            FfiExpr::Float(n) => {
                self.tag(2);
                self.f64(*n);
            }
            FfiExpr::Int(n) => {
                self.tag(3);
                self.i64(*n);
            }
            FfiExpr::String(s) => {
                self.tag(4);
                self.text(s);
            }
            FfiExpr::Now => self.tag(5),
            FfiExpr::SampleRate => self.tag(6),
            FfiExpr::Var(name) => {
                self.tag(7);
                self.text(name);
            }
            FfiExpr::Apply(function, args) => {
                self.tag(8);
                self.expr(function);
                self.list(args, Self::expr);
            }
            FfiExpr::Lambda(params, ret, body) => {
                self.tag(9);
                self.list(params, |m, FfiParam { name, ty }| {
                    m.text(name);
                    m.ty(&ty.0);
                });
                self.option(ret, |m, ty| m.ty(&ty.0));
                self.expr(body);
            }
            FfiExpr::Tuple(items) => {
                self.tag(10);
                self.list(items, Self::expr);
            }
            FfiExpr::Record(fields) => {
                self.tag(11);
                self.list(fields, |m, (name, expr)| {
                    m.text(name);
                    m.expr(expr);
                });
            }
        }
    }

    fn value(&mut self, value: &FfiValue) {
        match value {
            FfiValue::ErrorV => self.tag(0),
            FfiValue::Unit => self.tag(1),
            FfiValue::Number(n) => {
                self.tag(2);
                self.f64(*n);
            }
            FfiValue::String(s) => {
                self.tag(3);
                self.text(s);
            }
            FfiValue::Array(items) => {
                self.tag(4);
                self.list(items, Self::value);
            }
            FfiValue::Tuple(items) => {
                self.tag(5);
                self.list(items, Self::value);
            }
            FfiValue::Record(fields) => {
                self.tag(6);
                self.list(fields, |m, (name, value)| {
                    m.text(name);
                    m.value(value);
                });
            }
            FfiValue::Code(expr) => {
                self.tag(7);
                self.expr(expr);
            }
            FfiValue::TaggedUnion(tag, payload) => {
                self.tag(8);
                self.u64(*tag);
                self.value(payload);
            }
        }
    }
}

/// One type of each kind.
fn sample_types() -> Vec<PortableType> {
    let number = || Box::new(PortableType::Primitive(PType::Numeric));
    let text = || Box::new(PortableType::Primitive(PType::String));
    vec![
        PortableType::Primitive(PType::Unit),
        PortableType::Primitive(PType::Int),
        PortableType::Primitive(PType::Numeric),
        PortableType::Primitive(PType::String),
        PortableType::Array(number()),
        PortableType::Tuple(vec![*number(), *text()]),
        PortableType::Record(vec![
            ("freq".to_string(), *number(), true),
            ("名前".to_string(), *text(), false),
        ]),
        PortableType::Function(number(), text()),
        PortableType::Ref(number()),
        PortableType::Code(number()),
        PortableType::Union(vec![*number(), *text()]),
        PortableType::UserSum(
            "Shape".to_string(),
            vec![
                ("Empty".to_string(), None),
                ("Circle".to_string(), Some(*number())),
            ],
        ),
        PortableType::Boxed(number()),
        PortableType::TypeScheme(3),
        PortableType::TypeAlias("Alias".to_string()),
        PortableType::Any,
        PortableType::Failure,
        PortableType::Unknown,
    ]
}

/// One expression of each kind.
fn sample_exprs() -> Vec<FfiExpr> {
    let var = |name: &str| FfiExpr::Var(name.to_string());
    let number = || FfiType(PortableType::Primitive(PType::Numeric));
    let param = |name: &str| FfiParam {
        name: name.to_string(),
        ty: number(),
    };
    vec![
        FfiExpr::Handle(2),
        FfiExpr::Unit,
        FfiExpr::Float(0.5),
        FfiExpr::Int(-3),
        FfiExpr::String("文字".to_string()),
        FfiExpr::Now,
        FfiExpr::SampleRate,
        var("x"),
        FfiExpr::Apply(Box::new(var("f")), vec![var("x"), FfiExpr::Unit]),
        FfiExpr::Lambda(
            vec![param("a"), param("b")],
            Some(number()),
            Box::new(var("a")),
        ),
        FfiExpr::Lambda(vec![], None, Box::new(FfiExpr::Unit)),
        FfiExpr::Tuple(vec![var("x"), var("y")]),
        FfiExpr::Record(vec![("key".to_string(), var("x"))]),
    ]
}

/// One value of each kind, with all sample expressions as code.
fn sample_values() -> Vec<FfiValue> {
    let mut values = vec![
        FfiValue::ErrorV,
        FfiValue::Unit,
        FfiValue::Number(-1.5),
        FfiValue::String("文字".to_string()),
        FfiValue::Array(vec![FfiValue::Number(1.0), FfiValue::Number(2.0)]),
        FfiValue::Tuple(vec![FfiValue::Number(1.0), FfiValue::Unit]),
        FfiValue::Record(vec![("key".to_string(), FfiValue::Number(1.0))]),
        FfiValue::TaggedUnion(4, Box::new(FfiValue::Number(1.0))),
    ];
    values.extend(sample_exprs().into_iter().map(FfiValue::Code));
    values
}

/// Both directions have to agree with the definition.
fn assert_format<T: Serialize + DeserializeOwned + std::fmt::Debug>(data: &T, expected: Message) {
    assert_eq!(encode(data).unwrap(), expected.0, "writing {data:?}");
    let decoded: T = decode(&expected.0).unwrap();
    assert_eq!(format!("{decoded:?}"), format!("{data:?}"));
}

#[test]
fn test_format_of_types() {
    for ty in sample_types() {
        let mut expected = Message::new();
        expected.ty(&ty);
        assert_format(&FfiType(ty), expected);
    }
}

#[test]
fn test_format_of_macro_results() {
    for value in sample_values() {
        let mut expected = Message::new();
        expected.value(&value);
        assert_format(&value, expected);
    }
}

#[test]
fn test_format_of_macro_arguments() {
    let args: Vec<_> = sample_values()
        .into_iter()
        .zip(sample_types().into_iter().map(FfiType).cycle())
        .collect();
    let mut expected = Message::new();
    expected.list(&args, |m, (value, ty)| {
        m.value(value);
        m.ty(&ty.0);
    });
    assert_format(&args, expected);
}
