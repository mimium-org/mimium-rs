//! Storage for interning symbols, expressions and types during compilation.
//!
//! The global [`SessionGlobals`] instance keeps track of all identifiers and
//! AST nodes created while parsing.

use std::{
    borrow::Cow,
    collections::{BTreeMap, hash_map::DefaultHasher},
    fmt::{self, Display},
    hash::{BuildHasherDefault, Hash},
    path::PathBuf,
    sync::{
        LazyLock, Mutex,
        atomic::{AtomicPtr, Ordering},
    },
};

use serde::{Deserialize, Serialize};
use slotmap::SlotMap;
use string_interner::{StringInterner, backend::StringBackend};

use crate::{
    ast::Expr,
    dummy_span,
    types::{PType, RecordTypeField, Type},
    utils::metadata::{Location, Span},
};
slotmap::new_key_type! {
    pub struct ExprKey;
    pub struct TypeKey;
}

/// Interner whose hashes are the same in the host and in dynamic plugins.
///
/// The default hasher of `string_interner` keeps random seeds in a `static`, of
/// which each dynamic library has its own copy. In an interner shared with a
/// plugin, it would assign two symbols to the same string.
type SymbolInterner = StringInterner<StringBackend<usize>, BuildHasherDefault<DefaultHasher>>;

/// Global storages shared during compilation stages.
pub struct SessionGlobals {
    pub symbol_interner: SymbolInterner,
    pub expr_storage: SlotMap<ExprKey, Expr>,
    pub type_storage: SlotMap<TypeKey, Type>,
    pub loc_storage: BTreeMap<NodeId, Location>,
}

impl SessionGlobals {
    fn store_expr(&mut self, expr: Expr) -> ExprNodeId {
        let key = self.expr_storage.insert(expr);
        ExprNodeId(key)
    }

    fn store_loc<T: ToNodeId>(&mut self, node_id: T, loc: Location) {
        self.loc_storage.insert(node_id.to_node_id(), loc);
    }

    pub fn store_type(&mut self, ty: Type) -> TypeNodeId {
        let key = self.type_storage.insert(ty);
        TypeNodeId(key)
    }

    pub fn store_expr_with_location(&mut self, expr: Expr, loc: Location) -> ExprNodeId {
        let expr_id = self.store_expr(expr);
        self.store_loc(expr_id, loc);
        expr_id
    }

    pub fn store_type_with_location(&mut self, ty: Type, loc: Location) -> TypeNodeId {
        let type_id = self.store_type(ty);
        self.store_loc(type_id, loc);
        type_id
    }

    // TODO: in theory, instead of cloning, this can return &Expr with an
    // extended lifetime by `std::mem::transmute()` just like we do in
    // Symbol::as_str(). However, we would get segfault for some reason.
    //
    // cf. https://github.com/tomoyanonymous/mimium-rs/pull/27#issuecomment-2306226748
    pub fn get_expr(&self, expr_id: ExprNodeId) -> Expr {
        if cfg!(test) {
            self.expr_storage.get(expr_id.0).unwrap().clone()
        } else {
            unsafe { self.expr_storage.get_unchecked(expr_id.0) }.clone()
        }
    }

    pub fn get_type(&self, type_id: TypeNodeId) -> Type {
        if cfg!(test) {
            self.type_storage.get(type_id.0).unwrap().clone()
        } else {
            unsafe { self.type_storage.get_unchecked(type_id.0) }.clone()
        }
    }

    pub fn get_span<T: ToNodeId>(&self, node_id: T) -> Option<&Location> {
        self.loc_storage.get(&node_id.to_node_id())
    }
}

static SESSION_GLOBALS: LazyLock<Mutex<SessionGlobals>> = LazyLock::new(|| {
    Mutex::new(SessionGlobals {
        symbol_interner: SymbolInterner::new(),
        expr_storage: SlotMap::with_key(),
        type_storage: SlotMap::with_key(),
        loc_storage: BTreeMap::new(),
    })
});

/// Pointer to an external `Mutex<SessionGlobals>` for dynamic plugin support.
///
/// When a plugin DLL is loaded, the host passes a pointer to its own
/// `SESSION_GLOBALS` so the DLL shares the same interner. This avoids the
/// problem of interned IDs (TypeNodeId, ExprNodeId, Symbol) being invalid
/// across DLL boundaries.
static EXTERNAL_SESSION_GLOBALS: AtomicPtr<Mutex<SessionGlobals>> =
    AtomicPtr::new(std::ptr::null_mut());

/// Get a pointer to the host's session globals for sharing with plugins.
///
/// The returned pointer is valid for the lifetime of the program.
pub fn get_session_globals_ptr() -> *const std::ffi::c_void {
    &*SESSION_GLOBALS as *const Mutex<SessionGlobals> as *const std::ffi::c_void
}

/// Direct the current process to use an external session globals instance.
///
/// After this call, all interner operations (`with_session_globals`, `to_symbol`,
/// `into_id`, etc.) will use the provided mutex instead of the local copy.
/// This is intended for dynamic plugins (cdylib) that need to share the host
/// process's interner.
///
/// # Safety
///
/// The pointed-to `Mutex<SessionGlobals>` must remain valid for as long as
/// this module is in use. In practice, the host's `SESSION_GLOBALS` lives for
/// the entire program execution.
pub unsafe fn set_external_session_globals(ptr: *const std::ffi::c_void) {
    EXTERNAL_SESSION_GLOBALS.store(ptr as *mut Mutex<SessionGlobals>, Ordering::Release);
}

pub fn with_session_globals<R, F>(f: F) -> R
where
    F: FnOnce(&mut SessionGlobals) -> R,
{
    let external = EXTERNAL_SESSION_GLOBALS.load(Ordering::Acquire);
    let mutex: &Mutex<SessionGlobals> = if !external.is_null() {
        // SAFETY: set_external_session_globals guarantees the pointer is valid.
        unsafe { &*external }
    } else {
        &SESSION_GLOBALS
    };
    if let Ok(mut guard) = mutex.lock() {
        f(&mut guard)
    } else {
        panic!("Failed to acquire lock on SESSION_GLOBALS");
    }
}

#[derive(Default, Copy, Clone, PartialEq, Hash, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(transparent)]
pub struct Symbol(pub usize); //Symbol Trait is implemented on usize

pub trait ToSymbol {
    fn to_symbol(&self) -> Symbol;
}

impl<T: AsRef<str>> ToSymbol for T {
    fn to_symbol(&self) -> Symbol {
        Symbol(with_session_globals(|session_globals| {
            session_globals.symbol_interner.get_or_intern(self.as_ref())
        }))
    }
}
impl<'a> From<Symbol> for Cow<'a, str> {
    fn from(val: Symbol) -> Self {
        with_session_globals(|session_globals| {
            Cow::Owned(
                session_globals
                    .symbol_interner
                    .resolve(val.0)
                    .unwrap()
                    .to_string(),
            )
        })
    }
}
impl Symbol {
    pub fn as_str(&self) -> &str {
        with_session_globals(|session_globals| unsafe {
            // This transmute is needed to convince the borrow checker. Since
            // the session_global should exist until the end of the session,
            // this &str should live sufficiently long.
            std::mem::transmute::<&str, &str>(
                session_globals
                    .symbol_interner
                    .resolve(self.0)
                    .expect("invalid symbol"),
            )
        })
    }
}
impl AsRef<str> for Symbol {
    fn as_ref(&self) -> &str {
        with_session_globals(|session_globals| unsafe {
            // This transmute is needed to convince the borrow checker. Since
            // the session_global should exist until the end of the session,
            // this &str should live sufficiently long.
            std::mem::transmute::<&str, &str>(
                session_globals
                    .symbol_interner
                    .resolve(self.0)
                    .expect("invalid symbol"),
            )
        })
    }
}

// Note: to_string() is auto-implemented by this
impl Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}({})", self.as_str(), self.0)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub enum NodeId {
    ExprArena(ExprKey),
    TypeArena(TypeKey),
}

#[derive(Clone, Copy, Default, Serialize, Deserialize)]
#[serde(transparent)]
pub struct ExprNodeId(pub ExprKey);

#[derive(Clone, Copy, Default, Serialize, Deserialize)]
#[serde(transparent)]
pub struct TypeNodeId(pub TypeKey);

// traits required for Key trait

impl PartialEq for ExprNodeId {
    fn eq(&self, other: &Self) -> bool {
        self.to_expr() == other.to_expr() && self.to_span() == other.to_span()
    }
}

impl PartialEq for TypeNodeId {
    fn eq(&self, other: &Self) -> bool {
        self.to_type() == other.to_type() && self.to_span() == other.to_span()
    }
}
impl Eq for TypeNodeId {}
impl Hash for TypeNodeId {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.hash(state);
    }
}

impl state_tree::tree::SizedType for TypeNodeId {
    fn word_size(&self) -> u64 {
        // Delegate to the TypeNodeId::word_size() method and cast to u64
        self.word_size() as u64
    }
}

impl ExprNodeId {
    pub fn to_expr(&self) -> Expr {
        with_session_globals(|session_globals| session_globals.get_expr(*self))
    }

    pub fn to_span(&self) -> Span {
        with_session_globals(|session_globals| match session_globals.get_span(*self) {
            Some(loc) => loc.span.clone(),
            None => dummy_span!(),
        })
    }
    pub fn to_location(&self) -> Location {
        with_session_globals(|session_globals| match session_globals.get_span(*self) {
            Some(loc) => loc.clone(),
            None => Location {
                span: dummy_span!(),
                path: PathBuf::new(),
            },
        })
    }
}

impl TypeNodeId {
    pub fn to_type(&self) -> Type {
        with_session_globals(|session_globals| session_globals.get_type(*self))
    }

    pub fn to_span(&self) -> Span {
        with_session_globals(|session_globals| match session_globals.get_span(*self) {
            Some(loc) => loc.span.clone(),
            None => dummy_span!(),
        })
    }
    pub fn to_loc(&self) -> Location {
        let dummy_path = PathBuf::new();
        with_session_globals(|session_globals| match session_globals.get_span(*self) {
            Some(loc) => loc.clone(),
            None => Location {
                span: dummy_span!(),
                path: dummy_path,
            },
        })
    }
    // Flatten a composite type into a list of types so that the offset of the
    // element can be calculated easily. For example:
    //
    // original:       Tuple(float, function, Tuple(float, float))
    // flattened form: [float, function, float, float]
    pub fn flatten(&self) -> Vec<Self> {
        match self.to_type() {
            Type::Tuple(t) => t.iter().flat_map(|t| t.flatten()).collect::<Vec<_>>(),
            Type::Record(t) => t
                .iter()
                .flat_map(|RecordTypeField { ty, .. }| ty.flatten())
                .collect::<Vec<_>>(),
            _ => vec![*self],
        }
    }
}

pub trait ToNodeId {
    fn to_node_id(&self) -> NodeId;
}

impl ToNodeId for ExprNodeId {
    fn to_node_id(&self) -> NodeId {
        NodeId::ExprArena(self.0)
    }
}

impl ToNodeId for TypeNodeId {
    fn to_node_id(&self) -> NodeId {
        NodeId::TypeArena(self.0)
    }
}
impl std::fmt::Display for ExprNodeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let span = self.to_span();
        write!(f, "{:?},{}..{}", self.to_expr(), span.start, span.end)
    }
}
impl std::fmt::Debug for ExprNodeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let span = self.to_span();
        write!(f, "{:#?},{}..{}", self.to_expr(), span.start, span.end)
    }
}
impl std::fmt::Display for TypeNodeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let span = self.to_span();

        write!(f, "{:?},{}..{}", self.to_type(), span.start, span.end)
    }
}
impl std::fmt::Debug for TypeNodeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let span = self.to_span();

        write!(f, "{:#?},{}..{}", self.to_type(), span.start, span.end)
    }
}
