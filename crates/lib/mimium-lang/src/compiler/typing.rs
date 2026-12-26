use crate::ast::program::TypeAliasMap;
use crate::ast::{Expr, Literal, RecordField};
use crate::compiler::{EvalStage, intrinsics};
use crate::interner::{ExprKey, ExprNodeId, Symbol, ToSymbol, TypeKey, TypeNodeId};
use crate::pattern::{Pattern, TypedId, TypedPattern};
use crate::types::{IntermediateId, PType, RecordTypeField, Type, TypeSchemeId, TypeVar};
use crate::utils::metadata::Location;
use crate::utils::{environment::Environment, error::ReportableError};
use crate::{function, integer, numeric, unit};
use itertools::Itertools;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::PathBuf;
use std::sync::{Arc, RwLock};
use thiserror::Error;

mod unification;
pub(crate) use unification::Relation;
use unification::{Error as UnificationError, unify_types};

#[derive(Clone, Debug, Error)]
#[error("Type Inference Error")]
pub enum Error {
    TypeMismatch {
        left: (TypeNodeId, Location),
        right: (TypeNodeId, Location),
    },
    EscapeRequiresCodeType {
        found: (TypeNodeId, Location),
    },
    LengthMismatch {
        left: (usize, Location),
        right: (usize, Location),
    },
    PatternMismatch((TypeNodeId, Location), (Pattern, Location)),
    NonFunctionForLetRec(TypeNodeId, Location),
    NonFunctionForApply(TypeNodeId, Location),
    NonSupertypeArgument {
        location: Location,
        expected: TypeNodeId,
        found: TypeNodeId,
    },
    CircularType(Location, Location),
    IndexOutOfRange {
        len: u16,
        idx: u16,
        loc: Location,
    },
    IndexForNonTuple(Location, TypeNodeId),
    FieldForNonRecord(Location, TypeNodeId),
    FieldNotExist {
        field: Symbol,
        loc: Location,
        et: TypeNodeId,
    },
    DuplicateKeyInRecord {
        key: Vec<Symbol>,
        loc: Location,
    },
    DuplicateKeyInParams(Vec<(Symbol, Location)>),
    /// The error of records, which contains both subtypes and supertypes.
    IncompatibleKeyInRecord {
        left: (Vec<(Symbol, TypeNodeId)>, Location),
        right: (Vec<(Symbol, TypeNodeId)>, Location),
    },
    VariableNotFound(Symbol, Location),
    /// Module not found in the current scope
    ModuleNotFound {
        module_path: Vec<Symbol>,
        location: Location,
    },
    /// Member not found in a module
    MemberNotFound {
        module_path: Vec<Symbol>,
        member: Symbol,
        location: Location,
    },
    /// Attempted to access a private module member
    PrivateMemberAccess {
        module_path: Vec<Symbol>,
        member: Symbol,
        location: Location,
    },
    StageMismatch {
        variable: Symbol,
        expected_stage: EvalStage,
        found_stage: EvalStage,
        location: Location,
    },
    NonPrimitiveInFeed(Location),
    /// Constructor pattern doesn't match any variant of the union type
    ConstructorNotInUnion {
        constructor: Symbol,
        union_type: TypeNodeId,
        location: Location,
    },
    /// Expected a union type for constructor pattern matching
    ExpectedUnionType {
        found: TypeNodeId,
        location: Location,
    },
    /// Match expression is not exhaustive (missing patterns)
    NonExhaustiveMatch {
        missing_constructors: Vec<Symbol>,
        location: Location,
    },
    /// Recursive type alias detected (infinite expansion)
    RecursiveTypeAlias {
        type_name: Symbol,
        cycle: Vec<Symbol>,
        location: Location,
    },
    /// Private type accessed from outside its module
    PrivateTypeAccess {
        module_path: Vec<Symbol>,
        type_name: Symbol,
        location: Location,
    },
    /// Public function leaking private type in its signature
    PrivateTypeLeak {
        function_name: Symbol,
        private_type: Symbol,
        location: Location,
    },
}

impl ReportableError for Error {
    fn get_message(&self) -> String {
        match self {
            Error::TypeMismatch { .. } => format!("Type mismatch"),
            Error::EscapeRequiresCodeType { found: (ty, ..) } => {
                format!(
                    "Escape requires a code value, but found {}",
                    ty.to_type().to_string_for_error()
                )
            }
            Error::PatternMismatch(..) => format!("Pattern mismatch"),
            Error::LengthMismatch { .. } => format!("Length of the elements are different"),
            Error::NonFunctionForLetRec(_, _) => format!("`letrec` can take only function type."),
            Error::NonFunctionForApply(_, _) => {
                format!("This is not applicable because it is not a function type.")
            }
            Error::CircularType(_, _) => format!("Circular loop of type definition detected."),
            Error::IndexOutOfRange { len, idx, .. } => {
                format!("Length of tuple elements is {len} but index was {idx}")
            }
            Error::IndexForNonTuple(_, _) => {
                format!("Index access for non-tuple variable.")
            }
            Error::VariableNotFound(symbol, _) => {
                format!("Variable \"{symbol}\" not found in this scope")
            }
            Error::ModuleNotFound { module_path, .. } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                format!("Module \"{path_str}\" not found")
            }
            Error::MemberNotFound {
                module_path,
                member,
                ..
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                format!("Member \"{member}\" not found in module \"{path_str}\"")
            }
            Error::PrivateMemberAccess {
                module_path,
                member,
                ..
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                format!("Member \"{member}\" in module \"{path_str}\" is private")
            }
            Error::StageMismatch {
                variable,
                expected_stage,
                found_stage,
                ..
            } => {
                format!(
                    "Variable {variable} is defined in stage {} but accessed from stage {}",
                    found_stage.format_for_error(),
                    expected_stage.format_for_error()
                )
            }
            Error::NonPrimitiveInFeed(_) => {
                format!("Function that uses `self` cannot return function type.")
            }
            Error::DuplicateKeyInParams { .. } => {
                format!("Duplicate keys found in parameter list")
            }
            Error::DuplicateKeyInRecord { .. } => {
                format!("Duplicate keys found in record type")
            }
            Error::FieldForNonRecord { .. } => {
                format!("Field access for non-record variable.")
            }
            Error::FieldNotExist { field, .. } => {
                format!("Field \"{field}\" does not exist in the record type")
            }
            Error::IncompatibleKeyInRecord { .. } => {
                format!("Record type has incompatible keys.",)
            }

            Error::NonSupertypeArgument { .. } => {
                format!("Arguments for functions are less than required.")
            }
            Error::ConstructorNotInUnion { constructor, .. } => {
                format!("Constructor \"{constructor}\" is not a variant of the union type")
            }
            Error::ExpectedUnionType { found, .. } => {
                format!(
                    "Expected a union type but found {}",
                    found.to_type().to_string_for_error()
                )
            }
            Error::NonExhaustiveMatch {
                missing_constructors,
                ..
            } => {
                let missing = missing_constructors
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("Match expression is not exhaustive. Missing patterns: {missing}")
            }
            Error::RecursiveTypeAlias {
                type_name, cycle, ..
            } => {
                let cycle_str = cycle
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join(" -> ");
                format!(
                    "Recursive type alias '{type_name}' detected. Cycle: {cycle_str} -> {type_name}. Use 'type rec' to declare recursive types."
                )
            }
            Error::PrivateTypeAccess {
                module_path,
                type_name,
                ..
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                format!(
                    "Type '{type_name}' in module '{path_str}' is private and cannot be accessed from outside"
                )
            }
            Error::PrivateTypeLeak {
                function_name,
                private_type,
                ..
            } => {
                format!(
                    "Public function '{function_name}' cannot expose private type '{private_type}' in its signature"
                )
            }
        }
    }
    fn get_labels(&self) -> Vec<(Location, String)> {
        match self {
            Error::TypeMismatch {
                left: (lty, locl),
                right: (rty, locr),
            } => {
                let expected = lty.get_root().to_type().to_string_for_error();
                let found = rty.get_root().to_type().to_string_for_error();
                let is_dummy = |loc: &Location| {
                    loc.path.as_os_str().is_empty() || (loc.span.start == 0 && loc.span.end == 0)
                };
                let normalize_loc = |primary: &Location, fallback: &Location| {
                    let mut loc = if is_dummy(primary) {
                        fallback.clone()
                    } else {
                        primary.clone()
                    };

                    if loc.path.as_os_str().is_empty() {
                        loc.path = if !primary.path.as_os_str().is_empty() {
                            primary.path.clone()
                        } else {
                            fallback.path.clone()
                        };
                    }

                    if loc.span.start == 0 && loc.span.end == 0 {
                        if !(primary.span.start == 0 && primary.span.end == 0) {
                            loc.span = primary.span.clone();
                        } else if !(fallback.span.start == 0 && fallback.span.end == 0) {
                            loc.span = fallback.span.clone();
                        } else {
                            loc.span = 0..1;
                        }
                    }
                    loc
                };

                let left_loc = normalize_loc(locl, locr);
                let right_loc = normalize_loc(locr, &left_loc);
                if left_loc == right_loc {
                    vec![(
                        left_loc,
                        format!("expected type: {expected}, found type: {found}"),
                    )]
                } else {
                    vec![
                        (left_loc, format!("expected type: {expected}")),
                        (right_loc, format!("found type: {found}")),
                    ]
                }
            }
            Error::EscapeRequiresCodeType { found: (ty, loc) } => vec![(
                loc.clone(),
                format!(
                    "escape expects `Code(T)`, but found {}. Escaping nested code containers such as arrays of quoted values is not supported",
                    ty.to_type().to_string_for_error()
                ),
            )],
            Error::PatternMismatch((ty, loct), (pat, locp)) => vec![
                (loct.clone(), ty.to_type().to_string_for_error()),
                (locp.clone(), pat.to_string()),
            ],
            Error::LengthMismatch {
                left: (l, locl),
                right: (r, locr),
            } => vec![
                (locl.clone(), format!("The length is {l}")),
                (locr.clone(), format!("but the length for here is {r}")),
            ],
            Error::NonFunctionForLetRec(ty, loc) => {
                vec![(loc.clone(), ty.to_type().to_string_for_error())]
            }
            Error::NonFunctionForApply(ty, loc) => {
                vec![(loc.clone(), ty.to_type().to_string_for_error())]
            }
            Error::CircularType(loc1, loc2) => vec![
                (loc1.clone(), format!("Circular type happens here")),
                (loc2.clone(), format!("and here")),
            ],
            Error::IndexOutOfRange { loc, len, .. } => {
                vec![(loc.clone(), format!("Length for this tuple is {len}"))]
            }
            Error::IndexForNonTuple(loc, ty) => {
                vec![(
                    loc.clone(),
                    format!(
                        "This is not tuple type but {}",
                        ty.to_type().to_string_for_error()
                    ),
                )]
            }
            Error::VariableNotFound(symbol, loc) => {
                vec![(loc.clone(), format!("{symbol} is not defined"))]
            }
            Error::ModuleNotFound {
                module_path,
                location,
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                vec![(location.clone(), format!("Module \"{path_str}\" not found"))]
            }
            Error::MemberNotFound {
                module_path,
                member,
                location,
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                vec![(
                    location.clone(),
                    format!("\"{member}\" is not a member of \"{path_str}\""),
                )]
            }
            Error::PrivateMemberAccess {
                module_path,
                member,
                location,
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                vec![(
                    location.clone(),
                    format!("\"{member}\" in \"{path_str}\" is private and cannot be accessed"),
                )]
            }
            Error::StageMismatch {
                variable,
                expected_stage,
                found_stage,
                location,
            } => {
                vec![(
                    location.clone(),
                    format!(
                        "Variable \"{variable}\" defined in stage {} cannot be accessed from stage {}",
                        found_stage.format_for_error(),
                        expected_stage.format_for_error()
                    ),
                )]
            }
            Error::NonPrimitiveInFeed(loc) => {
                vec![(loc.clone(), format!("This cannot be function type."))]
            }
            Error::DuplicateKeyInRecord { key, loc } => {
                vec![(
                    loc.clone(),
                    format!(
                        "Duplicate keys \"{}\" found in record type",
                        key.iter()
                            .map(|s| s.to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    ),
                )]
            }
            Error::DuplicateKeyInParams(keys) => keys
                .iter()
                .map(|(key, loc)| {
                    (
                        loc.clone(),
                        format!("Duplicate key \"{key}\" found in parameter list"),
                    )
                })
                .collect(),
            Error::FieldForNonRecord(location, ty) => {
                vec![(
                    location.clone(),
                    format!(
                        "Field access for non-record type {}.",
                        ty.to_type().to_string_for_error()
                    ),
                )]
            }
            Error::FieldNotExist { field, loc, et } => vec![(
                loc.clone(),
                format!(
                    "Field \"{}\" does not exist in the type {}",
                    field,
                    et.to_type().to_string_for_error()
                ),
            )],
            Error::IncompatibleKeyInRecord {
                left: (left, lloc),
                right: (right, rloc),
            } => {
                vec![
                    (
                        lloc.clone(),
                        format!(
                            "the record here contains{}",
                            left.iter()
                                .map(|(key, ty)| format!(
                                    " \"{key}\":{}",
                                    ty.to_type().to_string_for_error()
                                ))
                                .collect::<Vec<_>>()
                                .join(", ")
                        ),
                    ),
                    (
                        rloc.clone(),
                        format!(
                            "but the record here contains {}",
                            right
                                .iter()
                                .map(|(key, ty)| format!(
                                    " \"{key}\":{}",
                                    ty.to_type().to_string_for_error()
                                ))
                                .collect::<Vec<_>>()
                                .join(", ")
                        ),
                    ),
                ]
            }

            Error::NonSupertypeArgument {
                location,
                expected,
                found,
            } => {
                vec![(
                    location.clone(),
                    format!(
                        "Type {} is not a supertype of the expected type {}",
                        found.to_type().to_string_for_error(),
                        expected.to_type().to_string_for_error()
                    ),
                )]
            }
            Error::ConstructorNotInUnion {
                constructor,
                union_type,
                location,
            } => {
                vec![(
                    location.clone(),
                    format!(
                        "Constructor \"{constructor}\" is not a variant of {}",
                        union_type.to_type().to_string_for_error()
                    ),
                )]
            }
            Error::ExpectedUnionType { found, location } => {
                vec![(
                    location.clone(),
                    format!(
                        "Expected a union type but found {}",
                        found.to_type().to_string_for_error()
                    ),
                )]
            }
            Error::NonExhaustiveMatch {
                missing_constructors,
                location,
            } => {
                let missing = missing_constructors
                    .iter()
                    .map(|s| format!("\"{s}\""))
                    .collect::<Vec<_>>()
                    .join(", ");
                vec![(location.clone(), format!("Missing patterns: {missing}"))]
            }
            Error::RecursiveTypeAlias {
                type_name,
                cycle,
                location,
            } => {
                let cycle_str = cycle
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join(" -> ");
                vec![(
                    location.clone(),
                    format!(
                        "Type alias '{type_name}' creates a cycle: {cycle_str} -> {type_name}. Consider using 'type rec' instead of 'type alias'."
                    ),
                )]
            }
            Error::PrivateTypeAccess {
                module_path,
                type_name,
                location,
            } => {
                let path_str = module_path
                    .iter()
                    .map(|s| s.to_string())
                    .collect::<Vec<_>>()
                    .join("::");
                vec![(
                    location.clone(),
                    format!("Type '{type_name}' in module '{path_str}' is private"),
                )]
            }
            Error::PrivateTypeLeak { location, .. } => {
                vec![(
                    location.clone(),
                    "private type leaked in public function signature".to_string(),
                )]
            }
        }
    }
}

/// Information about a constructor in a user-defined sum type
#[derive(Clone, Debug)]
pub struct ConstructorInfo {
    /// The type of the sum type this constructor belongs to
    pub sum_type: TypeNodeId,
    /// The index (tag) of this constructor in the sum type
    pub tag_index: usize,
    /// Optional payload type for this constructor
    pub payload_type: Option<TypeNodeId>,
}

/// Map from constructor name to its info
pub type ConstructorEnv = HashMap<Symbol, ConstructorInfo>;

/// Result of looking up a field in a (possibly wrapped) type.
enum FieldLookup {
    /// Field was found with this type.
    Found(TypeNodeId),
    /// A record was reached but the field was not present.
    RecordWithoutField,
    /// No record type could be reached.
    NotRecord,
}

#[derive(Clone, Debug)]
pub struct InferContext {
    interm_idx: IntermediateId,
    typescheme_idx: TypeSchemeId,
    level: u64,
    stage: EvalStage,
    instantiated_map: BTreeMap<TypeSchemeId, TypeNodeId>, //from type scheme to typevar
    generalize_map: BTreeMap<IntermediateId, TypeSchemeId>,
    /// Type variables whose record type was inferred only from field accesses.
    /// Further accesses may add fields to them, unlike to a known record.
    open_record_vars: BTreeSet<IntermediateId>,
    result_memo: BTreeMap<ExprKey, TypeNodeId>,
    /// Types of the default values for each binding of a function whose parameters all
    /// have one. The function type does not tell the types of the default values, and
    /// for a single parameter not even that the argument may be left out.
    /// Keyed by the type node of the binding, so that shadowed names are distinct.
    all_default_types: BTreeMap<TypeKey, Vec<TypeNodeId>>,
    explicit_type_param_scopes: Vec<BTreeMap<Symbol, TypeNodeId>>,
    file_path: PathBuf,
    pub env: Environment<(TypeNodeId, EvalStage)>,
    /// Constructor environment for user-defined sum types
    pub constructor_env: ConstructorEnv,
    /// Type alias resolution map
    pub type_aliases: HashMap<Symbol, TypeNodeId>,
    /// Module information for visibility checking
    module_info: Option<crate::ast::program::ModuleInfo>,
    /// Match expressions to check for exhaustiveness after type resolution
    match_expressions: Vec<(ExprNodeId, TypeNodeId)>,
    pub errors: Vec<Error>,
    /// Debug: unique ID for this infer_root call
    pub infer_root_id: usize,
}
struct TypeCycle(pub Vec<Symbol>);

impl InferContext {
    pub fn new(
        builtins: &[(Symbol, TypeNodeId)],
        file_path: PathBuf,
        type_declarations: Option<&crate::ast::program::TypeDeclarationMap>,
        type_aliases: Option<&crate::ast::program::TypeAliasMap>,
        module_info: Option<crate::ast::program::ModuleInfo>,
    ) -> Self {
        let mut res = Self {
            interm_idx: Default::default(),
            typescheme_idx: Default::default(),
            level: Default::default(),
            stage: EvalStage::Stage(0), // Start at stage 0
            instantiated_map: Default::default(),
            generalize_map: Default::default(),
            open_record_vars: Default::default(),
            result_memo: Default::default(),
            all_default_types: Default::default(),
            explicit_type_param_scopes: Default::default(),
            file_path,
            env: Environment::<(TypeNodeId, EvalStage)>::default(),
            constructor_env: Default::default(),
            type_aliases: Default::default(),
            module_info,
            match_expressions: Default::default(),
            errors: Default::default(),
            infer_root_id: usize::MAX,
        };
        res.env.extend();
        // Intrinsic types are persistent (available at all stages)
        let intrinsics = Self::intrinsic_types()
            .into_iter()
            .map(|(name, ty)| (name, (ty, EvalStage::Persistent)))
            .collect::<Vec<_>>();
        res.env.add_bind(&intrinsics);
        // Builtins are also persistent
        let builtins = builtins
            .iter()
            .map(|(name, ty)| (*name, (*ty, EvalStage::Persistent)))
            .collect::<Vec<_>>();
        res.env.add_bind(&builtins);
        // Register user-defined type constructors
        if let Some(type_decls) = type_declarations {
            res.register_type_declarations(type_decls);
        }
        // Register type aliases
        if let Some(type_aliases) = type_aliases {
            res.register_type_aliases(type_aliases);
        }
        res
    }

    fn is_explicit_type_param_name(name: Symbol) -> bool {
        let s = name.as_str();
        s.len() == 1 && s.as_bytes()[0].is_ascii_lowercase()
    }

    fn collect_explicit_type_params_in_type(ty: TypeNodeId, out: &mut BTreeMap<Symbol, Location>) {
        match ty.to_type() {
            Type::TypeAlias(name) if Self::is_explicit_type_param_name(name) => {
                out.entry(name).or_insert_with(|| ty.to_loc());
            }
            Type::Array(elem) | Type::Ref(elem) | Type::Code(elem) | Type::Boxed(elem) => {
                Self::collect_explicit_type_params_in_type(elem, out);
            }
            Type::Tuple(elems) | Type::Union(elems) => elems
                .iter()
                .for_each(|elem| Self::collect_explicit_type_params_in_type(*elem, out)),
            Type::Record(fields) => fields
                .iter()
                .for_each(|field| Self::collect_explicit_type_params_in_type(field.ty, out)),
            Type::Function { arg, ret } => {
                Self::collect_explicit_type_params_in_type(arg, out);
                Self::collect_explicit_type_params_in_type(ret, out);
            }
            _ => {}
        }
    }

    fn with_explicit_type_param_scope_from_types<T>(
        &mut self,
        types: &[TypeNodeId],
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let mut collected = BTreeMap::<Symbol, Location>::new();
        types
            .iter()
            .for_each(|ty| Self::collect_explicit_type_params_in_type(*ty, &mut collected));
        let map = collected
            .into_iter()
            .map(|(name, loc)| {
                let ty = self
                    .lookup_explicit_type_param(name)
                    .unwrap_or_else(|| self.gen_typescheme(loc));
                (name, ty)
            })
            .collect::<BTreeMap<_, _>>();
        self.explicit_type_param_scopes.push(map);
        let res = f(self);
        let _ = self.explicit_type_param_scopes.pop();
        res
    }

    fn lookup_explicit_type_param(&self, name: Symbol) -> Option<TypeNodeId> {
        self.explicit_type_param_scopes
            .iter()
            .rev()
            .find_map(|scope| scope.get(&name).copied())
    }

    /// Register type declarations from ModuleInfo into the constructor environment
    /// Register type declarations from ModuleInfo into the constructor environment
    fn register_type_declarations(
        &mut self,
        type_declarations: &crate::ast::program::TypeDeclarationMap,
    ) {
        // First pass: Create all UserSum types without recursive wrapping
        // and register type names so that TypeAlias can be resolved
        let mut sum_types: std::collections::HashMap<Symbol, TypeNodeId> =
            std::collections::HashMap::new();

        for (type_name, decl_info) in type_declarations {
            let variants = &decl_info.variants;
            let variant_data: Vec<(Symbol, Option<TypeNodeId>)> =
                variants.iter().map(|v| (v.name, v.payload)).collect();

            let sum_type = Type::UserSum {
                name: *type_name,
                variants: variant_data.clone(),
            }
            .into_id();

            sum_types.insert(*type_name, sum_type);
            // Register the type name itself as Persistent so it's accessible from all stages
            self.env
                .add_bind(&[(*type_name, (sum_type, EvalStage::Persistent))]);
        }

        // Second pass: For recursive types, wrap self-references in Boxed
        for (type_name, decl_info) in type_declarations {
            if !decl_info.is_recursive {
                continue;
            }

            let variants = &decl_info.variants;
            let sum_type_id = sum_types[type_name];

            // Transform recursive references to Boxed
            let variant_data: Vec<(Symbol, Option<TypeNodeId>)> = variants
                .iter()
                .map(|v| {
                    let wrapped_payload = v.payload.map(|payload_type| {
                        Self::wrap_recursive_refs_static(payload_type, *type_name, sum_type_id)
                    });
                    (v.name, wrapped_payload)
                })
                .collect();

            // Update the UserSum type with wrapped variants
            let new_sum_type = Type::UserSum {
                name: *type_name,
                variants: variant_data.clone(),
            }
            .into_id();

            // Update the binding as Persistent
            self.env
                .add_bind(&[(*type_name, (new_sum_type, EvalStage::Persistent))]);

            // Register each constructor
            for (tag_index, (variant_name, payload_type)) in variant_data.iter().enumerate() {
                self.constructor_env.insert(
                    *variant_name,
                    ConstructorInfo {
                        sum_type: new_sum_type,
                        tag_index,
                        payload_type: *payload_type,
                    },
                );
            }
        }

        // Register constructors for non-recursive types
        for (type_name, decl_info) in type_declarations {
            if decl_info.is_recursive {
                continue;
            }

            let sum_type = sum_types[type_name];
            let variants = &decl_info.variants;

            for (tag_index, variant) in variants.iter().enumerate() {
                self.constructor_env.insert(
                    variant.name,
                    ConstructorInfo {
                        sum_type,
                        tag_index,
                        payload_type: variant.payload,
                    },
                );
            }
        }

        // Check for recursive type declarations (not allowed without 'rec' keyword)
        self.check_type_declaration_recursion(type_declarations);
    }

    /// Wrap direct self-references in Boxed type for recursive type declarations
    /// This is a static function that transforms TypeAlias(self_name) -> Boxed(sum_type_id)
    /// in Tuple/Record positions. Does NOT recurse into Function/Array which already provide indirection.
    fn wrap_recursive_refs_static(
        ty: TypeNodeId,
        self_name: Symbol,
        sum_type_id: TypeNodeId,
    ) -> TypeNodeId {
        match ty.to_type() {
            Type::TypeAlias(name) if name == self_name => {
                // Direct self-reference: wrap the sum type in Boxed
                Type::Boxed(sum_type_id).into_id()
            }
            Type::Tuple(elements) => {
                // Recursively wrap in tuple elements
                let wrapped_elements: Vec<TypeNodeId> = elements
                    .iter()
                    .map(|&elem| Self::wrap_recursive_refs_static(elem, self_name, sum_type_id))
                    .collect();
                Type::Tuple(wrapped_elements).into_id()
            }
            Type::Record(fields) => {
                // Recursively wrap in record fields
                let wrapped_fields: Vec<RecordTypeField> = fields
                    .iter()
                    .map(|field| RecordTypeField {
                        key: field.key,
                        ty: Self::wrap_recursive_refs_static(field.ty, self_name, sum_type_id),
                        has_default: field.has_default,
                    })
                    .collect();
                Type::Record(wrapped_fields).into_id()
            }
            Type::Union(elements) => {
                // Recursively wrap in union elements
                let wrapped_elements: Vec<TypeNodeId> = elements
                    .iter()
                    .map(|&elem| Self::wrap_recursive_refs_static(elem, self_name, sum_type_id))
                    .collect();
                Type::Union(wrapped_elements).into_id()
            }
            // Do NOT recurse into Function, Array, Code, or Boxed - they already provide indirection
            _ => ty,
        }
    }

    /// Check for recursive references in type declarations
    /// Recursion is only allowed when the `rec` keyword is used
    fn check_type_declaration_recursion(
        &mut self,
        type_declarations: &crate::ast::program::TypeDeclarationMap,
    ) {
        for (type_name, decl_info) in type_declarations {
            // Skip the recursion check for types declared with `type rec`
            if decl_info.is_recursive {
                continue;
            }
            if let Some(location) =
                self.is_type_declaration_recursive(*type_name, &decl_info.variants)
            {
                self.errors.push(Error::RecursiveTypeAlias {
                    type_name: *type_name,
                    cycle: vec![*type_name],
                    location,
                });
            }
        }
    }

    /// Check if a type declaration contains recursive references
    /// Returns Some(location) if recursion is found, None otherwise
    fn is_type_declaration_recursive(
        &self,
        type_name: Symbol,
        variants: &[crate::ast::program::VariantDef],
    ) -> Option<Location> {
        variants.iter().find_map(|variant| {
            variant
                .payload
                .filter(|&payload_type| self.type_references_name(payload_type, type_name))
                .map(|payload_type| payload_type.to_loc())
        })
    }

    /// Check if a type references a specific type name (for recursion detection)
    fn type_references_name(&self, type_id: TypeNodeId, target_name: Symbol) -> bool {
        match type_id.to_type() {
            Type::TypeAlias(name) if name == target_name => true,
            Type::TypeAlias(name) => {
                // Follow type alias to see if it eventually references target
                if let Some(resolved_type) = self.type_aliases.get(&name) {
                    self.type_references_name(*resolved_type, target_name)
                } else {
                    false
                }
            }
            Type::Function { arg, ret } => {
                self.type_references_name(arg, target_name)
                    || self.type_references_name(ret, target_name)
            }
            Type::Tuple(elements) | Type::Union(elements) => elements
                .iter()
                .any(|t| self.type_references_name(*t, target_name)),
            Type::Array(elem) | Type::Code(elem) => self.type_references_name(elem, target_name),
            Type::Boxed(inner) => self.type_references_name(inner, target_name),
            Type::Record(fields) => fields
                .iter()
                .any(|f| self.type_references_name(f.ty, target_name)),
            Type::UserSum { name, .. } if name == target_name => true,
            Type::UserSum { variants, .. } => variants
                .iter()
                .filter_map(|(_, payload)| *payload)
                .any(|p| self.type_references_name(p, target_name)),
            _ => false,
        }
    }

    /// Register type aliases from ModuleInfo into the type environment
    fn register_type_aliases(&mut self, type_aliases: &crate::ast::program::TypeAliasMap) {
        // Store type aliases for resolution during unification
        for (alias_name, target_type) in type_aliases {
            self.type_aliases.insert(*alias_name, *target_type);
            // Also add to environment for name resolution
            self.env
                .add_bind(&[(*alias_name, (*target_type, EvalStage::Persistent))]);
        }

        // Check for circular type aliases
        self.check_type_alias_cycles(type_aliases);
    }

    /// Check for circular references in type aliases
    fn check_type_alias_cycles(&mut self, type_aliases: &TypeAliasMap) {
        let errors: Vec<_> = type_aliases
            .iter()
            .filter_map(|(alias_name, target_type)| {
                Self::detect_type_alias_cycle(*alias_name, type_aliases).map(|cycle| {
                    Error::RecursiveTypeAlias {
                        type_name: *alias_name,
                        cycle,
                        location: target_type.to_loc(),
                    }
                })
            })
            .collect();

        self.errors.extend(errors);
    }

    /// Detect a cycle starting from a given type alias name
    /// Returns Some(cycle) if a cycle is found, None otherwise
    fn detect_type_alias_cycle(start: Symbol, type_aliases: &TypeAliasMap) -> Option<Vec<Symbol>> {
        Self::detect_cycle_helper(start, vec![], type_aliases).map(|t| t.0)
    }

    /// Helper function for cycle detection
    fn detect_cycle_helper(
        current: Symbol,
        path: Vec<Symbol>,
        type_aliases: &TypeAliasMap,
    ) -> Option<TypeCycle> {
        // If we've seen this type before in the current path, we have a cycle
        if let Some(cycle_start) = path.iter().position(|&s| s == current) {
            return Some(TypeCycle(path[cycle_start..].to_vec()));
        }

        let new_path = [path, vec![current]].concat();

        type_aliases.get(&current).and_then(|target_type| {
            Self::find_type_aliases_in_type(*target_type)
                .into_iter()
                .find_map(|ref_alias| {
                    Self::detect_cycle_helper(ref_alias, new_path.clone(), type_aliases)
                })
        })
    }

    /// Find all type alias names referenced in a type
    fn find_type_aliases_in_type(type_id: TypeNodeId) -> Vec<Symbol> {
        match type_id.to_type() {
            Type::TypeAlias(name) => vec![name],
            Type::Function { arg, ret } => {
                let mut aliases = Self::find_type_aliases_in_type(arg);
                aliases.extend(Self::find_type_aliases_in_type(ret));
                aliases
            }
            Type::Tuple(elements) | Type::Union(elements) => elements
                .iter()
                .flat_map(|t| Self::find_type_aliases_in_type(*t))
                .collect(),
            Type::Array(elem) | Type::Code(elem) => Self::find_type_aliases_in_type(elem),
            Type::Record(fields) => fields
                .iter()
                .flat_map(|f| Self::find_type_aliases_in_type(f.ty))
                .collect(),
            Type::UserSum { variants, .. } => variants
                .iter()
                .filter_map(|(_, payload)| *payload)
                .flat_map(Self::find_type_aliases_in_type)
                .collect(),
            _ => vec![],
        }
    }

    /// Resolve type aliases recursively
    pub fn resolve_type_alias(&self, type_id: TypeNodeId) -> TypeNodeId {
        match type_id.to_type() {
            Type::TypeAlias(alias_name) => {
                let resolved_alias_name = self.resolve_type_alias_symbol_fallback(alias_name);
                if let Some(resolved_type) = self.type_aliases.get(&resolved_alias_name) {
                    // Recursively resolve in case the alias points to another alias
                    self.resolve_type_alias(*resolved_type)
                } else {
                    type_id // Return original if not found (shouldn't happen)
                }
            }
            _ => type_id.apply_fn(|t| self.resolve_type_alias(t)),
        }
    }
}
impl InferContext {
    const TUPLE_BINOP_MAX_ARITY: usize = 16;

    fn intrinsic_types() -> Vec<(Symbol, TypeNodeId)> {
        let binop_ty = function!(vec![numeric!(), numeric!()], numeric!());
        let binop_names = [
            intrinsics::ADD,
            intrinsics::SUB,
            intrinsics::MULT,
            intrinsics::DIV,
            intrinsics::MODULO,
            intrinsics::POW,
            intrinsics::GT,
            intrinsics::LT,
            intrinsics::GE,
            intrinsics::LE,
            intrinsics::EQ,
            intrinsics::NE,
            intrinsics::AND,
            intrinsics::OR,
        ];
        let uniop_ty = function!(vec![numeric!()], numeric!());
        let uniop_names = [
            intrinsics::NEG,
            intrinsics::MEM,
            intrinsics::SIN,
            intrinsics::COS,
            intrinsics::ABS,
            intrinsics::LOG,
            intrinsics::SQRT,
        ];

        let binds = binop_names.map(|n| (n.to_symbol(), binop_ty));
        let unibinds = uniop_names.map(|n| (n.to_symbol(), uniop_ty));
        [
            (
                intrinsics::DELAY.to_symbol(),
                function!(vec![numeric!(), numeric!(), numeric!()], numeric!()),
            ),
            (
                intrinsics::TOFLOAT.to_symbol(),
                function!(vec![integer!()], numeric!()),
            ),
        ]
        .into_iter()
        .chain(binds)
        .chain(unibinds)
        .collect()
    }

    fn is_tuple_arithmetic_binop_label(label: Symbol) -> bool {
        matches!(
            label.as_str(),
            intrinsics::ADD | intrinsics::SUB | intrinsics::MULT | intrinsics::DIV
        )
    }

    fn try_get_tuple_arithmetic_binop_label(&self, fun: ExprNodeId) -> Option<Symbol> {
        match fun.to_expr() {
            Expr::Var(name) if Self::is_tuple_arithmetic_binop_label(name) => Some(name),
            _ => None,
        }
    }

    fn resolve_for_tuple_binop(&self, ty: TypeNodeId) -> TypeNodeId {
        let resolved_alias = self.resolve_type_alias(ty);
        Self::substitute_type(resolved_alias)
    }

    fn type_loc_or_expr_loc(&self, ty: TypeNodeId, expr_loc: &Location) -> Location {
        let ty_loc = ty.to_loc();
        if ty_loc.path.as_os_str().is_empty() {
            expr_loc.clone()
        } else {
            ty_loc
        }
    }

    fn is_numeric_scalar_for_tuple_binop(&self, ty: TypeNodeId) -> bool {
        matches!(
            self.resolve_for_tuple_binop(ty).to_type(),
            Type::Primitive(PType::Numeric) | Type::Primitive(PType::Int)
        )
    }

    fn make_tuple_binop_arity_error(&self, actual_arity: usize, loc: &Location) -> Error {
        Error::TypeMismatch {
            left: (
                Type::Tuple(vec![numeric!(); Self::TUPLE_BINOP_MAX_ARITY])
                    .into_id_with_location(loc.clone()),
                loc.clone(),
            ),
            right: (
                Type::Tuple(vec![numeric!(); actual_arity]).into_id_with_location(loc.clone()),
                loc.clone(),
            ),
        }
    }

    fn infer_tuple_arithmetic_binop_type_rec(
        &mut self,
        lhs_ty: TypeNodeId,
        rhs_ty: TypeNodeId,
        loc: &Location,
        errs: &mut Vec<Error>,
    ) -> Option<TypeNodeId> {
        let lhs_resolved = self.resolve_for_tuple_binop(lhs_ty);
        let rhs_resolved = self.resolve_for_tuple_binop(rhs_ty);

        match (lhs_resolved.to_type(), rhs_resolved.to_type()) {
            (Type::Tuple(lhs_elems), Type::Tuple(rhs_elems)) => {
                if lhs_elems.len() != rhs_elems.len() {
                    errs.push(Error::TypeMismatch {
                        left: (lhs_ty, loc.clone()),
                        right: (rhs_ty, loc.clone()),
                    });
                    return None;
                }
                if lhs_elems.len() > Self::TUPLE_BINOP_MAX_ARITY {
                    errs.push(self.make_tuple_binop_arity_error(lhs_elems.len(), loc));
                    return None;
                }

                let result_elems = lhs_elems
                    .iter()
                    .zip(rhs_elems.iter())
                    .filter_map(|(lt, rt)| {
                        self.infer_tuple_arithmetic_binop_type_rec(*lt, *rt, loc, errs)
                    })
                    .collect::<Vec<_>>();

                if result_elems.len() != lhs_elems.len() {
                    None
                } else {
                    Some(Type::Tuple(result_elems).into_id_with_location(loc.clone()))
                }
            }
            (Type::Tuple(tuple_elems), _) => {
                if tuple_elems.len() > Self::TUPLE_BINOP_MAX_ARITY {
                    errs.push(self.make_tuple_binop_arity_error(tuple_elems.len(), loc));
                    return None;
                }
                if !self.is_numeric_scalar_for_tuple_binop(rhs_ty) {
                    let rhs_loc = self.type_loc_or_expr_loc(rhs_ty, loc);
                    errs.push(Error::TypeMismatch {
                        left: (numeric!(), rhs_loc.clone()),
                        right: (rhs_ty, rhs_loc),
                    });
                    return None;
                }

                let result_elems = tuple_elems
                    .iter()
                    .filter_map(|elem_ty| {
                        self.infer_tuple_arithmetic_binop_type_rec(*elem_ty, rhs_ty, loc, errs)
                    })
                    .collect::<Vec<_>>();

                if result_elems.len() != tuple_elems.len() {
                    None
                } else {
                    Some(Type::Tuple(result_elems).into_id_with_location(loc.clone()))
                }
            }
            (_, Type::Tuple(tuple_elems)) => {
                if tuple_elems.len() > Self::TUPLE_BINOP_MAX_ARITY {
                    errs.push(self.make_tuple_binop_arity_error(tuple_elems.len(), loc));
                    return None;
                }
                if !self.is_numeric_scalar_for_tuple_binop(lhs_ty) {
                    let lhs_loc = self.type_loc_or_expr_loc(lhs_ty, loc);
                    errs.push(Error::TypeMismatch {
                        left: (numeric!(), lhs_loc.clone()),
                        right: (lhs_ty, lhs_loc),
                    });
                    return None;
                }

                let result_elems = tuple_elems
                    .iter()
                    .filter_map(|elem_ty| {
                        self.infer_tuple_arithmetic_binop_type_rec(lhs_ty, *elem_ty, loc, errs)
                    })
                    .collect::<Vec<_>>();

                if result_elems.len() != tuple_elems.len() {
                    None
                } else {
                    Some(Type::Tuple(result_elems).into_id_with_location(loc.clone()))
                }
            }
            _ => {
                let mut valid = true;
                if !self.is_numeric_scalar_for_tuple_binop(lhs_ty) {
                    let lhs_loc = self.type_loc_or_expr_loc(lhs_ty, loc);
                    errs.push(Error::TypeMismatch {
                        left: (numeric!(), lhs_loc.clone()),
                        right: (lhs_ty, lhs_loc),
                    });
                    valid = false;
                }
                if !self.is_numeric_scalar_for_tuple_binop(rhs_ty) {
                    let rhs_loc = self.type_loc_or_expr_loc(rhs_ty, loc);
                    errs.push(Error::TypeMismatch {
                        left: (numeric!(), rhs_loc.clone()),
                        right: (rhs_ty, rhs_loc),
                    });
                    valid = false;
                }
                if valid { Some(numeric!()) } else { None }
            }
        }
    }

    fn infer_tuple_arithmetic_binop_type(
        &mut self,
        lhs_ty: TypeNodeId,
        rhs_ty: TypeNodeId,
        loc: Location,
    ) -> Result<TypeNodeId, Vec<Error>> {
        let mut errs = vec![];
        let result_ty = self.infer_tuple_arithmetic_binop_type_rec(lhs_ty, rhs_ty, &loc, &mut errs);
        if !errs.is_empty() {
            return Err(errs);
        }
        result_ty.ok_or_else(|| {
            vec![Error::TypeMismatch {
                left: (lhs_ty, loc.clone()),
                right: (rhs_ty, loc),
            }]
        })
    }

    fn is_auto_spread_endpoint_type(&self, ty: TypeNodeId) -> bool {
        matches!(
            self.resolve_for_tuple_binop(ty).to_type(),
            Type::Primitive(PType::Numeric)
                | Type::Primitive(PType::Int)
                | Type::Intermediate(_)
                | Type::TypeScheme(_)
                | Type::Unknown
                | Type::Failure
        )
    }

    fn auto_spread_param_endpoint_type(&self, param_ty: TypeNodeId) -> Option<TypeNodeId> {
        let resolved = self.resolve_for_tuple_binop(param_ty);
        match resolved.to_type() {
            Type::Record(fields) if fields.len() == 1 => Some(fields[0].ty),
            _ => Some(resolved),
        }
    }

    fn is_numeric_to_numeric_function_for_auto_spread(&self, fn_ty: TypeNodeId) -> bool {
        let resolved = self.resolve_for_tuple_binop(fn_ty);
        matches!(
            resolved.to_type(),
            Type::Function { arg, ret }
                if self
                    .auto_spread_param_endpoint_type(arg)
                    .is_some_and(|endpoint| self.is_auto_spread_endpoint_type(endpoint))
                    && self.is_auto_spread_endpoint_type(ret)
        )
    }

    fn infer_auto_spread_type_rec(
        &mut self,
        arg_ty: TypeNodeId,
        loc: &Location,
        errs: &mut Vec<Error>,
    ) -> Option<TypeNodeId> {
        let resolved = self.resolve_for_tuple_binop(arg_ty);
        match resolved.to_type() {
            Type::Tuple(elems) => {
                if elems.len() > Self::TUPLE_BINOP_MAX_ARITY {
                    errs.push(self.make_tuple_binop_arity_error(elems.len(), loc));
                    return None;
                }
                let mapped = elems
                    .iter()
                    .filter_map(|elem_ty| self.infer_auto_spread_type_rec(*elem_ty, loc, errs))
                    .collect::<Vec<_>>();
                if mapped.len() != elems.len() {
                    None
                } else {
                    Some(Type::Tuple(mapped).into_id_with_location(loc.clone()))
                }
            }
            _ => {
                if self.is_numeric_scalar_for_tuple_binop(arg_ty) {
                    Some(numeric!())
                } else {
                    let arg_loc = self.type_loc_or_expr_loc(arg_ty, loc);
                    errs.push(Error::TypeMismatch {
                        left: (numeric!(), arg_loc.clone()),
                        right: (arg_ty, arg_loc),
                    });
                    None
                }
            }
        }
    }

    fn infer_auto_spread_type(
        &mut self,
        fn_ty: TypeNodeId,
        arg_ty: TypeNodeId,
        loc: Location,
    ) -> Result<TypeNodeId, Vec<Error>> {
        let mut errs = vec![];
        let result_ty = self.infer_auto_spread_type_rec(arg_ty, &loc, &mut errs);
        if !errs.is_empty() {
            return Err(errs);
        }
        result_ty.ok_or_else(|| {
            vec![Error::TypeMismatch {
                left: (arg_ty, loc.clone()),
                right: (arg_ty, loc),
            }]
        })
    }

    /// Get the type associated with a constructor name from a union or user-defined sum type
    /// For primitive types in unions like `float | string`, the constructor names are "float" and "string"
    /// For user-defined sum types, returns Unit for payloadless constructors
    fn get_constructor_type_from_union(
        &self,
        union_ty: TypeNodeId,
        constructor_name: Symbol,
    ) -> TypeNodeId {
        // First, try to look up the constructor directly in constructor_env.
        // This handles cases where the union type is still an unresolved intermediate type.
        if let Some(constructor_info) = self.constructor_env.get(&constructor_name) {
            return constructor_info.payload_type.unwrap_or_else(|| unit!());
        }

        let resolved = Self::substitute_type(union_ty);
        match resolved.to_type() {
            Type::Union(variants) => {
                // Find a variant that matches the constructor name
                for variant_ty in variants.iter() {
                    let variant_resolved = Self::substitute_type(*variant_ty);
                    let variant_name = Self::type_constructor_name(&variant_resolved.to_type());
                    if variant_name == Some(constructor_name) {
                        return *variant_ty;
                    }
                }
                // Constructor not found in union - return Unknown as placeholder
                Type::Unknown.into_id_with_location(union_ty.to_loc())
            }
            Type::UserSum { name: _, variants } => {
                // Check if constructor_name is one of the variants
                if let Some((_, payload_ty)) =
                    variants.iter().find(|(name, _)| *name == constructor_name)
                {
                    // Return the payload type if available, otherwise Unit
                    payload_ty.unwrap_or_else(|| unit!())
                } else {
                    Type::Unknown.into_id_with_location(union_ty.to_loc())
                }
            }
            // If not a union type, check if it matches the constructor directly
            other => {
                let type_name = Self::type_constructor_name(&other);
                if type_name == Some(constructor_name) {
                    resolved
                } else {
                    Type::Unknown.into_id_with_location(union_ty.to_loc())
                }
            }
        }
    }

    /// Get the constructor name for a type (used for matching in union types)
    /// Primitive types use their type name as constructor (e.g., "float", "string")
    fn type_constructor_name(ty: &Type) -> Option<Symbol> {
        match ty {
            Type::Primitive(PType::Numeric) => Some("float".to_symbol()),
            Type::Primitive(PType::String) => Some("string".to_symbol()),
            Type::Primitive(PType::Int) => Some("int".to_symbol()),
            Type::Primitive(PType::Unit) => Some("unit".to_symbol()),
            // For other types, we don't have built-in constructor names yet
            _ => None,
        }
    }

    /// Add bindings for a match pattern to the current environment
    /// Handles variable bindings, tuple patterns, and nested patterns
    fn add_pattern_bindings(&mut self, pattern: &crate::ast::MatchPattern, ty: TypeNodeId) {
        use crate::ast::MatchPattern;
        // Resolve the type to its concrete form (unwrap intermediate types)
        let resolved_ty = ty.get_root().to_type();
        match pattern {
            MatchPattern::Variable(var) => {
                self.env.add_bind(&[(*var, (ty, self.stage))]);
            }
            MatchPattern::Wildcard => {
                // No bindings for wildcard
            }
            MatchPattern::Literal(_) => {
                // No bindings for literal patterns
            }
            MatchPattern::Tuple(patterns) => {
                // For tuple patterns, we need to bind each element
                // The type should be a tuple type with matching elements
                if let Type::Tuple(elem_types) = resolved_ty {
                    for (pat, elem_ty) in patterns.iter().zip(elem_types.iter()) {
                        self.add_pattern_bindings(pat, *elem_ty);
                    }
                } else {
                    // If we have a single-element tuple pattern, try to unwrap and bind
                    // This handles the case of Tuple([inner_pattern]) where we should
                    // pass the type directly to the inner pattern
                    if patterns.len() == 1 {
                        self.add_pattern_bindings(&patterns[0], ty);
                    }
                }
            }
            MatchPattern::Constructor(_, inner) => {
                // For constructor patterns, recursively handle the inner pattern
                if let Some(inner_pat) = inner {
                    self.add_pattern_bindings(inner_pat, ty);
                }
            }
        }
    }

    /// Check a pattern against a type and add variable bindings
    /// This is used for tuple patterns in multi-scrutinee matching
    fn check_pattern_against_type(
        &mut self,
        pattern: &crate::ast::MatchPattern,
        ty: TypeNodeId,
        loc: &Location,
    ) {
        use crate::ast::MatchPattern;
        match pattern {
            MatchPattern::Literal(lit) => {
                // For literal patterns, unify with expected type
                let pat_ty = match lit {
                    crate::ast::Literal::Int(_) | crate::ast::Literal::Float(_) => {
                        Type::Primitive(PType::Numeric).into_id_with_location(loc.clone())
                    }
                    _ => Type::Failure.into_id_with_location(loc.clone()),
                };
                let _ = self.unify_types(ty, pat_ty);
            }
            MatchPattern::Wildcard => {
                // Wildcard matches anything, no binding
            }
            MatchPattern::Variable(var) => {
                // Bind variable to the expected type
                self.env.add_bind(&[(*var, (ty, self.stage))]);
            }
            MatchPattern::Constructor(constructor_name, inner) => {
                // Get the payload type for this constructor from the union/enum type
                let binding_ty = self.get_constructor_type_from_union(ty, *constructor_name);
                if let Some(inner_pat) = inner {
                    self.add_pattern_bindings(inner_pat, binding_ty);
                }
            }
            MatchPattern::Tuple(patterns) => {
                // Recursively check nested tuple pattern
                let resolved_ty = ty.get_root().to_type();
                if let Type::Tuple(elem_types) = resolved_ty {
                    for (pat, elem_ty) in patterns.iter().zip(elem_types.iter()) {
                        self.check_pattern_against_type(pat, *elem_ty, loc);
                    }
                }
            }
        }
    }

    fn unwrap_result(&mut self, res: Result<TypeNodeId, Vec<Error>>) -> TypeNodeId {
        match res {
            Ok(t) => t,
            Err(mut e) => {
                let loc = &e[0].get_labels()[0].0; //todo
                self.errors.append(&mut e);
                Type::Failure.into_id_with_location(loc.clone())
            }
        }
    }
    fn get_typescheme(&mut self, tvid: IntermediateId, loc: Location) -> TypeNodeId {
        self.generalize_map.get(&tvid).cloned().map_or_else(
            || self.gen_typescheme(loc),
            |id| Type::TypeScheme(id).into_id(),
        )
    }
    fn gen_typescheme(&mut self, loc: Location) -> TypeNodeId {
        let res = Type::TypeScheme(self.typescheme_idx).into_id_with_location(loc);
        self.typescheme_idx.0 += 1;
        res
    }

    fn gen_intermediate_type_with_location(&mut self, loc: Location) -> TypeNodeId {
        let res = Type::Intermediate(Arc::new(RwLock::new(TypeVar::new(
            self.interm_idx,
            self.level,
        ))))
        .into_id_with_location(loc);
        self.interm_idx.0 += 1;
        res
    }

    fn resolve_type_alias_symbol_fallback(&self, name: Symbol) -> Symbol {
        if name.as_str().contains('$') {
            return name;
        }

        if let Some(ref module_info) = self.module_info
            && let Some(mapped) = module_info.use_alias_map.get(&name)
        {
            return *mapped;
        }

        if self.type_aliases.contains_key(&name) {
            return name;
        }

        // Also check type_declarations directly (for UserSum types defined without module prefix)
        if let Some(ref module_info) = self.module_info
            && module_info.type_declarations.contains_key(&name)
        {
            return name;
        }

        // Search for mangled names ending with $<name> in both type_aliases and type_declarations
        let suffix = format!("${}", name.as_str());
        let mut candidates: Vec<Symbol> = self
            .type_aliases
            .keys()
            .copied()
            .filter(|symbol| symbol.as_str().ends_with(&suffix))
            .collect();

        if let Some(ref module_info) = self.module_info {
            candidates.extend(
                module_info
                    .type_declarations
                    .keys()
                    .copied()
                    .filter(|symbol| symbol.as_str().ends_with(&suffix)),
            );
        }

        if candidates.len() == 1 {
            candidates[0]
        } else {
            name
        }
    }

    fn convert_unknown_to_intermediate(&mut self, t: TypeNodeId, loc: Location) -> TypeNodeId {
        match t.to_type() {
            Type::Unknown => self.gen_intermediate_type_with_location(loc.clone()),
            Type::TypeAlias(name) => {
                if Self::is_explicit_type_param_name(name) {
                    return self
                        .lookup_explicit_type_param(name)
                        .unwrap_or_else(|| self.gen_typescheme(loc.clone()));
                }
                let resolved_name = self.resolve_type_alias_symbol_fallback(name);

                log::trace!(
                    "Resolving TypeAlias: {} -> {}",
                    name.as_str(),
                    resolved_name.as_str()
                );

                // Check visibility if module_info is available
                if let Some(ref module_info) = self.module_info
                    && let Some(&is_public) = module_info.visibility_map.get(&resolved_name)
                    && !is_public
                {
                    // Type is private - report error for accessing it from outside
                    let type_path: Vec<&str> = resolved_name.as_str().split('$').collect();
                    if type_path.len() > 1 {
                        // This is a module member type
                        let module_path: Vec<crate::interner::Symbol> = type_path
                            [..type_path.len() - 1]
                            .iter()
                            .map(ToSymbol::to_symbol)
                            .collect();
                        let type_name = type_path.last().unwrap().to_symbol();

                        // Report error for private type access
                        self.errors.push(Error::PrivateTypeAccess {
                            module_path,
                            type_name,
                            location: loc.clone(),
                        });
                    }
                }

                // Resolve type alias by looking it up in the environment
                match self.lookup(resolved_name, loc.clone()) {
                    Ok(resolved_ty) => {
                        let resolved_ty = self.resolve_type_alias(resolved_ty);
                        let resolved_ty =
                            self.convert_unknown_to_intermediate(resolved_ty, loc.clone());
                        log::trace!(
                            "Resolved TypeAlias {} to {}",
                            resolved_name.as_str(),
                            resolved_ty.to_type()
                        );
                        resolved_ty
                    }
                    Err(_) => {
                        log::warn!(
                            "TypeAlias {} not found, treating as Unknown",
                            resolved_name.as_str()
                        );
                        // If not found, treat as Unknown and convert to intermediate
                        self.gen_intermediate_type_with_location(loc.clone())
                    }
                }
            }
            _ => t.apply_fn(|t| self.convert_unknown_to_intermediate(t, loc.clone())),
        }
    }

    fn provisional_lambda_function_type(
        &mut self,
        params: &[TypedId],
        rtype: Option<TypeNodeId>,
        loc: Location,
    ) -> TypeNodeId {
        let param_fields = params
            .iter()
            .map(|param| {
                let annotated_ty =
                    self.convert_unknown_to_intermediate(param.ty, param.ty.to_loc());
                RecordTypeField {
                    key: param.id,
                    ty: self.resolve_type_alias(annotated_ty),
                    has_default: param.default_value.is_some(),
                }
            })
            .collect::<Vec<_>>();

        let arg_ty = match param_fields.len() {
            0 => Type::Primitive(PType::Unit).into_id_with_location(loc.clone()),
            1 => param_fields[0].ty,
            _ => Type::Record(param_fields).into_id_with_location(loc.clone()),
        };

        let ret_ty = rtype
            .map(|ret| {
                let annotated_ret = self.convert_unknown_to_intermediate(ret, ret.to_loc());
                self.resolve_type_alias(annotated_ret)
            })
            .unwrap_or_else(|| self.gen_intermediate_type_with_location(loc.clone()));

        Type::Function {
            arg: arg_ty,
            ret: ret_ty,
        }
        .into_id_with_location(loc)
    }

    fn provisional_letrec_binding_type(
        &mut self,
        id: &TypedId,
        body: ExprNodeId,
        loc: Location,
    ) -> TypeNodeId {
        match body.to_expr() {
            Expr::Lambda(params, rtype, _) => {
                let has_explicit_lambda_signature = params
                    .iter()
                    .any(|param| !matches!(param.ty.to_type(), Type::Unknown))
                    || rtype.is_some();

                if has_explicit_lambda_signature || matches!(id.ty.to_type(), Type::Unknown) {
                    self.provisional_lambda_function_type(params.as_slice(), rtype, loc)
                } else {
                    self.convert_unknown_to_intermediate(id.ty, id.ty.to_loc())
                }
            }
            _ if !matches!(id.ty.to_type(), Type::Unknown) => {
                self.convert_unknown_to_intermediate(id.ty, id.ty.to_loc())
            }
            _ => self.convert_unknown_to_intermediate(id.ty, id.ty.to_loc()),
        }
    }

    /// Check if a symbol is public based on the visibility map
    fn is_public(&self, name: &Symbol) -> bool {
        let resolved_name = self.resolve_type_alias_symbol_fallback(*name);
        self.module_info
            .as_ref()
            .and_then(|info| info.visibility_map.get(&resolved_name))
            .is_some_and(|vis| *vis)
    }

    fn is_private(&self, name: &Symbol) -> bool {
        !self.is_public(name)
    }

    /// Check if a public function leaks private types in its signature
    fn check_private_type_leak(&mut self, name: Symbol, ty: TypeNodeId, loc: Location) {
        // Check if the function is public
        if !self.is_public(&name) {
            return; // Private functions can use private types
        }

        // Check if the type contains any private type references
        if let Some(type_name) = self.contains_private_type(ty) {
            self.errors.push(Error::PrivateTypeLeak {
                function_name: name,
                private_type: type_name,
                location: loc,
            });
        }
    }

    /// Recursively check if a type contains references to private types
    /// Returns Some(type_name) if a private type is found
    fn contains_private_type(&self, ty: TypeNodeId) -> Option<Symbol> {
        let resolved = Self::substitute_type(ty);
        match resolved.to_type() {
            Type::TypeAlias(name) => {
                if Self::is_explicit_type_param_name(name) {
                    return None;
                }
                let resolved_name = self.resolve_type_alias_symbol_fallback(name);
                // Check if this type alias is private
                if self.is_private(&resolved_name) {
                    return Some(resolved_name);
                }

                // If it's a qualified name, extract type name and check visibility
                let name_str = name.as_str();
                if name_str.contains("::") {
                    let parts: Vec<&str> = name_str.split("::").collect();
                    if parts.len() >= 2 {
                        let module_path: Vec<Symbol> = parts[..parts.len() - 1]
                            .iter()
                            .map(|s| s.to_symbol())
                            .collect();
                        let type_name = parts[parts.len() - 1].to_symbol();

                        let module_path_str = module_path
                            .iter()
                            .map(|s| s.as_str())
                            .collect::<Vec<_>>()
                            .join("::");
                        let mangled_name =
                            format!("{}::{}", module_path_str, type_name.as_str()).to_symbol();

                        if self.is_private(&mangled_name) {
                            return Some(type_name);
                        }
                    }
                }
                None
            }
            Type::Function { arg, ret } => {
                // Check argument type (can be a single type or a record of multiple args)
                if let Some(private_type) = self.contains_private_type(arg) {
                    return Some(private_type);
                }
                // Check return type
                self.contains_private_type(ret)
            }
            Type::Tuple(ref elements) => {
                for elem_ty in elements.iter() {
                    if let Some(private_type) = self.contains_private_type(*elem_ty) {
                        return Some(private_type);
                    }
                }
                None
            }
            Type::Array(elem_ty) => self.contains_private_type(elem_ty),
            Type::Record(ref fields) => {
                for field in fields.iter() {
                    if let Some(private_type) = self.contains_private_type(field.ty) {
                        return Some(private_type);
                    }
                }
                None
            }
            Type::Union(ref variants) => {
                for variant_ty in variants.iter() {
                    if let Some(private_type) = self.contains_private_type(*variant_ty) {
                        return Some(private_type);
                    }
                }
                None
            }
            Type::Ref(inner_ty) => self.contains_private_type(inner_ty),
            Type::Code(inner_ty) => self.contains_private_type(inner_ty),
            Type::Boxed(inner_ty) => self.contains_private_type(inner_ty),
            Type::UserSum { name, variants } => {
                // Check if the user-defined sum type itself is private
                if self.is_private(&name) {
                    return Some(name);
                }

                // Check payload types of variants
                for (_variant_name, payload_ty_opt) in variants.iter() {
                    if let Some(payload_ty) = payload_ty_opt
                        && let Some(private_type) = self.contains_private_type(*payload_ty)
                    {
                        return Some(private_type);
                    }
                }
                None
            }
            Type::Intermediate(_)
            | Type::Primitive(_)
            | Type::TypeScheme(_)
            | Type::Any
            | Type::Failure
            | Type::Unknown => None,
        }
    }

    fn convert_unify_error(&self, e: UnificationError) -> Error {
        let gen_loc = |span| Location::new(span, self.file_path.clone());
        match e {
            UnificationError::TypeMismatch {
                left: (left, lspan),
                right: (right, rspan),
            } => Error::TypeMismatch {
                left: (left, gen_loc(lspan)),
                right: (right, gen_loc(rspan)),
            },
            UnificationError::LengthMismatch {
                left: (left, lspan),
                right: (right, rspan),
            } => Error::LengthMismatch {
                left: (left.len(), gen_loc(lspan)),
                right: (right.len(), gen_loc(rspan)),
            },
            UnificationError::CircularType { left, right } => {
                Error::CircularType(gen_loc(left), gen_loc(right))
            }
            UnificationError::ImcompatibleRecords {
                left: (left, lspan),
                right: (right, rspan),
            } => Error::IncompatibleKeyInRecord {
                left: (left, gen_loc(lspan)),
                right: (right, gen_loc(rspan)),
            },
        }
    }
    fn unify_types(&self, t1: TypeNodeId, t2: TypeNodeId) -> Result<Relation, Vec<Error>> {
        // Resolve type aliases before unification
        let resolved_t1 = self.resolve_type_alias(t1);
        let resolved_t2 = self.resolve_type_alias(t2);

        unify_types(resolved_t1, resolved_t2)
            .map_err(|e| e.into_iter().map(|e| self.convert_unify_error(e)).collect())
    }
    // helper function
    fn merge_rel_result(
        &self,
        rel1: Result<Relation, Vec<Error>>,
        rel2: Result<Relation, Vec<Error>>,
        t1: TypeNodeId,
        t2: TypeNodeId,
    ) -> Result<(), Vec<Error>> {
        match (rel1, rel2) {
            (Ok(Relation::Identical), Ok(Relation::Identical)) => Ok(()),
            (Ok(_), Ok(_)) => Err(vec![Error::TypeMismatch {
                left: (t1, Location::new(t1.to_span(), self.file_path.clone())),
                right: (t2, Location::new(t2.to_span(), self.file_path.clone())),
            }]),
            (Err(e1), Err(e2)) => Err(e1.into_iter().chain(e2).collect()),
            (Err(e), _) | (_, Err(e)) => Err(e),
        }
    }
    pub fn substitute_type(t: TypeNodeId) -> TypeNodeId {
        match t.to_type() {
            Type::Intermediate(cell) => {
                let TypeVar { parent, .. } = &*cell.read().unwrap() as &TypeVar;
                match parent {
                    Some(p) => Self::substitute_type(*p),
                    None => Type::Unknown.into_id_with_location(t.to_loc()),
                }
            }
            _ => t.apply_fn(Self::substitute_type),
        }
    }

    fn substitute_all_intermediates(&mut self) {
        let mut e_list = self
            .result_memo
            .iter()
            .map(|(e, t)| (*e, Self::substitute_type(*t)))
            .collect::<Vec<_>>();

        e_list.iter_mut().for_each(|(e, t)| {
            log::trace!("e: {:?} t: {}", e, t.to_type());
            let _old = self.result_memo.insert(*e, *t);
        })
    }

    fn generalize(&mut self, t: TypeNodeId) -> TypeNodeId {
        match t.to_type() {
            Type::Intermediate(tvar) => {
                let &TypeVar { level, var, .. } = &*tvar.read().unwrap() as &TypeVar;
                if level > self.level {
                    self.get_typescheme(var, t.to_loc())
                } else {
                    t
                }
            }
            _ => t.apply_fn(|t| self.generalize(t)),
        }
    }

    fn instantiate(&mut self, t: TypeNodeId) -> TypeNodeId {
        match t.to_type() {
            Type::TypeScheme(id) => {
                log::debug!("instantiate typescheme id: {id:?}");
                if let Some(tvar) = self.instantiated_map.get(&id) {
                    *tvar
                } else {
                    let res = self.gen_intermediate_type_with_location(t.to_loc());
                    self.instantiated_map.insert(id, res);
                    res
                }
            }
            _ => t.apply_fn(|t| self.instantiate(t)),
        }
    }

    fn instantiate_fresh(&mut self, t: TypeNodeId) -> TypeNodeId {
        self.instantiated_map.clear();
        let res = self.instantiate(t);
        self.instantiated_map.clear();
        res
    }

    // Note: the third argument `span` is used for the error location in case of
    // type mismatch. This is needed because `t`'s span refers to the location
    // where it originally defined (e.g. the explicit return type of the
    // function) and is not necessarily the same as where the error happens.
    fn bind_pattern(
        &mut self,
        pat: (TypedPattern, Location),
        body: (TypeNodeId, Location),
    ) -> Result<TypeNodeId, Vec<Error>> {
        let (TypedPattern { pat, ty, .. }, loc_p) = pat;
        let (body_t, loc_b) = body.clone();
        let should_generalize =
            !matches!(&pat, Pattern::Single(id) if *id == "record_update_temp".to_symbol());
        let is_record_pattern = matches!(&pat, Pattern::Record(_));
        let mut bind_item = |pat| {
            let newloc = ty.to_loc();
            let ity = self.gen_intermediate_type_with_location(newloc.clone());
            let p = TypedPattern::new(pat, ity);
            self.bind_pattern((p, newloc.clone()), (ity, newloc))
        };
        let pat_t = match pat {
            Pattern::Single(id) => {
                let pat_t = self.convert_unknown_to_intermediate(ty, loc_p);
                log::trace!("bind {} : {}", id, pat_t.to_type());
                self.env.add_bind(&[(id, (pat_t, self.stage))]);
                Ok::<TypeNodeId, Vec<Error>>(pat_t)
            }
            Pattern::Placeholder => {
                // Placeholder doesn't bind anything, just check the type
                let pat_t = self.convert_unknown_to_intermediate(ty, loc_p);
                log::trace!("bind _ (placeholder) : {}", pat_t.to_type());
                Ok::<TypeNodeId, Vec<Error>>(pat_t)
            }
            Pattern::Tuple(pats) => {
                let elems = pats.iter().map(|p| bind_item(p.clone())).try_collect()?; //todo multiple errors
                let res = Type::Tuple(elems).into_id_with_location(loc_p);
                let target = self.convert_unknown_to_intermediate(ty, loc_b);
                let rel = self.unify_types(res, target)?;
                Ok(res)
            }
            Pattern::Record(items) => {
                let res = items
                    .iter()
                    .map(|(key, v)| {
                        bind_item(v.clone()).map(|ty| RecordTypeField {
                            key: *key,
                            ty,
                            has_default: false,
                        })
                    })
                    .try_collect()?; //todo multiple errors
                let res = Type::Record(res).into_id_with_location(loc_p);
                let target = self.convert_unknown_to_intermediate(ty, loc_b);
                let rel = self.unify_types(res, target)?;
                Ok(res)
            }
            Pattern::Error => Err(vec![Error::PatternMismatch(
                (
                    Type::Failure.into_id_with_location(loc_p.clone()),
                    loc_b.clone(),
                ),
                (pat, loc_p.clone()),
            )]),
        }?;
        let loc_pat = pat_t.to_loc();
        // Destructuring only tells which fields the value has at least, just like
        // field accesses do.
        if is_record_pattern && let Type::Intermediate(tv) = body_t.get_root().to_type() {
            let var = tv.read().unwrap().var;
            self.open_record_vars.insert(var);
        }
        let rel = self.unify_types(pat_t, body_t)?;
        if let Some(field) = self.find_missing_field(pat_t, body_t) {
            return Err(vec![Error::FieldNotExist {
                field,
                loc: loc_pat,
                et: body_t,
            }]);
        }
        if should_generalize {
            Ok(self.generalize(pat_t))
        } else {
            Ok(pat_t)
        }
    }

    /// Types of the default values when `body` is a function whose parameters all have one.
    /// They must be inferred before the function is bound, in the scope of its definition.
    fn infer_all_default_types(&mut self, body: ExprNodeId) -> Option<Vec<TypeNodeId>> {
        let Expr::Lambda(params, _, _) = body.to_expr() else {
            return None;
        };
        let defaults = params
            .iter()
            .map(|param| param.default_value)
            .collect::<Option<Vec<_>>>()
            .filter(|defaults| !defaults.is_empty())?;
        Some(
            defaults
                .into_iter()
                .map(|default| self.infer_type_unwrapping(default))
                .collect(),
        )
    }

    fn register_all_default_types(&mut self, name: Symbol, default_types: Option<Vec<TypeNodeId>>) {
        let bound_key = self.env.lookup(&name).map(|(ty, _stage)| ty.0);
        if let (Some(key), Some(default_types)) = (bound_key, default_types) {
            self.all_default_types.insert(key, default_types);
        }
    }

    /// Infer the call `f({..})` of a function whose parameters all have default values.
    fn infer_all_defaults_call(
        &mut self,
        fun: ExprNodeId,
        args: &[ExprNodeId],
    ) -> Result<Option<TypeNodeId>, Vec<Error>> {
        if !Expr::is_all_defaults_args(args) {
            return Ok(None);
        }
        let Expr::Var(name) = fun.to_expr() else {
            return Ok(None);
        };
        let Some(default_types) = self
            .env
            .lookup(&name)
            .and_then(|(ty, _stage)| self.all_default_types.get(&ty.0).cloned())
        else {
            return Ok(None);
        };
        let fn_ty = self.infer_type_unwrapping(fun);
        let Type::Function { arg, ret } = self.peel_to_inner(fn_ty).to_type() else {
            return Ok(None);
        };
        let param_types = match (default_types.as_slice(), self.peel_to_inner(arg).to_type()) {
            ([_], _) => vec![arg],
            (_, Type::Record(fields)) => fields.iter().map(|field| field.ty).collect(),
            _ => return Ok(None),
        };
        param_types
            .into_iter()
            .zip(default_types)
            .try_for_each(|(param_ty, default_ty)| {
                let default_ty = self.instantiate_fresh(default_ty);
                self.unify_types(param_ty, default_ty).map(|_| ())
            })?;
        Ok(Some(ret))
    }

    pub fn lookup(&self, name: Symbol, loc: Location) -> Result<TypeNodeId, Error> {
        use crate::utils::environment::LookupRes;
        let lookup_res = self.env.lookup_cls(&name);
        match lookup_res {
            LookupRes::Local((ty, bound_stage)) if self.stage == *bound_stage => Ok(*ty),
            LookupRes::UpValue(_, (ty, bound_stage)) if self.stage == *bound_stage => Ok(*ty),
            LookupRes::Global((ty, bound_stage))
                if self.stage == *bound_stage || *bound_stage == EvalStage::Persistent =>
            {
                Ok(*ty)
            }
            LookupRes::None => Err(Error::VariableNotFound(name, loc)),
            LookupRes::Local((_, bound_stage))
            | LookupRes::UpValue(_, (_, bound_stage))
            | LookupRes::Global((_, bound_stage)) => Err(Error::StageMismatch {
                variable: name,
                expected_stage: self.stage,
                found_stage: *bound_stage,
                location: loc,
            }),
        }
    }

    /// Resolve a type through intermediate type variables, type aliases, and
    /// single-element wrappers, returning the concrete inner type.
    fn peel_to_inner(&self, ty: TypeNodeId) -> TypeNodeId {
        let resolved = self.resolve_type_alias(ty);
        match resolved.to_type() {
            Type::Intermediate(tv) => {
                let tv = tv.read().unwrap();
                let next = tv.parent.unwrap_or(tv.bound.lower);
                if next.0 == resolved.0 {
                    resolved
                } else {
                    self.peel_to_inner(next)
                }
            }
            Type::Tuple(elems) if elems.len() == 1 => self.peel_to_inner(elems[0]),
            _ => resolved,
        }
    }

    /// Look up `field` in a type that may be wrapped in intermediates,
    /// type aliases, or single-element tuples.
    fn lookup_field_in_type(&self, ty: TypeNodeId, field: Symbol) -> FieldLookup {
        let peeled = self.peel_to_inner(ty);
        match peeled.to_type() {
            Type::Record(fields) => fields
                .iter()
                .find(|f| f.key == field)
                .map(|f| FieldLookup::Found(f.ty))
                .unwrap_or(FieldLookup::RecordWithoutField),
            _ => FieldLookup::NotRecord,
        }
    }

    /// Type-check a field access expression (`expr.field`).
    ///
    /// Three cases:
    /// 1. Completely unresolved intermediate — constrain with `{field: ?a}`.
    /// 2. Resolves to a record containing `field` — return the field type.
    /// 3. Record exists but `field` is missing — extend the record if it was
    ///    inferred from field accesses, otherwise report an error.
    fn infer_field_access(
        &mut self,
        et: TypeNodeId,
        field: Symbol,
        loc: Location,
    ) -> Result<TypeNodeId, Vec<Error>> {
        // Case 1: completely unresolved intermediate — constrain as {field: ?a}.
        if let Type::Intermediate(tv) = et.to_type() {
            let is_unresolved = {
                let tv = tv.read().unwrap();
                let lower_is_record_like = match tv.bound.lower.to_type() {
                    Type::Record(_) => true,
                    Type::Tuple(elems) => elems.len() == 1,
                    _ => false,
                };
                tv.parent.is_none() && !lower_is_record_like
            };
            if is_unresolved {
                let field_ty = self.gen_intermediate_type_with_location(loc.clone());
                let expected = Type::Record(vec![RecordTypeField {
                    key: field,
                    ty: field_ty,
                    has_default: false,
                }])
                .into_id_with_location(loc);
                let _rel = self.unify_types(et, expected)?;
                let var = tv.read().unwrap().var;
                self.open_record_vars.insert(var);
                return Ok(field_ty);
            }
        }

        // Cases 2 & 3: peel wrappers and look up the field in the record.
        match self.lookup_field_in_type(et, field) {
            FieldLookup::Found(field_ty) => Ok(field_ty),
            FieldLookup::RecordWithoutField => self.extend_record_with_field(et, field, loc),
            FieldLookup::NotRecord => Err(vec![Error::FieldForNonRecord(loc, et)]),
        }
    }

    /// Check whether `ty` is a type variable whose record type may still grow.
    fn is_open_record(&self, ty: TypeNodeId) -> bool {
        match ty.to_type() {
            Type::Intermediate(tv) => {
                let (var, parent) = {
                    let guard = tv.read().unwrap();
                    (guard.var, guard.parent)
                };
                self.open_record_vars.contains(&var)
                    || parent.is_some_and(|parent| self.is_open_record(parent))
            }
            _ => false,
        }
    }

    /// Find a field that `required` has but `actual` lacks, including nested records.
    fn find_missing_field(&self, required: TypeNodeId, actual: TypeNodeId) -> Option<Symbol> {
        match (
            self.peel_to_inner(required).to_type(),
            self.peel_to_inner(actual).to_type(),
        ) {
            (Type::Record(required), Type::Record(actual)) => {
                required
                    .iter()
                    .find_map(|r| match actual.iter().find(|a| a.key == r.key) {
                        Some(a) => self.find_missing_field(r.ty, a.ty),
                        None => (!r.has_default).then_some(r.key),
                    })
            }
            _ => None,
        }
    }

    /// Add `field` to a record type that was inferred from earlier field accesses,
    /// e.g. for the parameter in `|r| r.a + r.b`. Any other record has a fixed set
    /// of fields, so the access is reported as `FieldNotExist`.
    fn extend_record_with_field(
        &mut self,
        et: TypeNodeId,
        field: Symbol,
        loc: Location,
    ) -> Result<TypeNodeId, Vec<Error>> {
        if self.is_open_record(et)
            && let Type::Intermediate(tv) = et.to_type()
        {
            let existing_fields = {
                let tv = tv.read().unwrap();
                match tv.parent.map(|p| p.to_type()) {
                    Some(Type::Record(fields)) => Some(fields),
                    _ => match tv.bound.lower.to_type() {
                        Type::Record(fields) => Some(fields),
                        _ => None,
                    },
                }
            };
            if let Some(mut fields) = existing_fields {
                let field_ty = self.gen_intermediate_type_with_location(loc.clone());
                if fields.iter().all(|f| f.key != field) {
                    fields.push(RecordTypeField {
                        key: field,
                        ty: field_ty,
                        has_default: false,
                    });
                }
                let extended = Type::Record(fields).into_id_with_location(loc);
                // Directly update the Intermediate's parent to the extended
                // record. We cannot use `unify_types` here because it calls
                // `get_root()`, which follows the parent chain past the
                // Intermediate to the old (incomplete) parent Record — ending
                // up in a Record-Record unification that never updates the
                // Intermediate itself.
                {
                    let mut guard = tv.write().unwrap();
                    guard.parent = Some(extended);
                }
                return Ok(field_ty);
            }
        }
        Err(vec![Error::FieldNotExist { field, loc, et }])
    }

    pub(crate) fn infer_type_literal(e: &Literal, loc: Location) -> Result<TypeNodeId, Error> {
        let pt = match e {
            Literal::Float(_) | Literal::Now | Literal::SampleRate => PType::Numeric,
            Literal::Int(_s) => PType::Int,
            Literal::String(_s) => PType::String,
            Literal::SelfLit => panic!("\"self\" should not be shown at type inference stage"),
            Literal::PlaceHolder => panic!("\"_\" should not be shown at type inference stage"),
        };
        Ok(Type::Primitive(pt).into_id_with_location(loc))
    }
    fn infer_vec(&mut self, e: &[ExprNodeId]) -> Result<Vec<TypeNodeId>, Vec<Error>> {
        e.iter().map(|e| self.infer_type(*e)).try_collect()
    }

    fn infer_type_levelup(&mut self, e: ExprNodeId) -> TypeNodeId {
        self.level += 1;
        let res = self.infer_type_unwrapping(e);
        self.level -= 1;
        res
    }
    pub fn infer_type(&mut self, e: ExprNodeId) -> Result<TypeNodeId, Vec<Error>> {
        if let Some(r) = self.result_memo.get(&e.0) {
            //use cached result
            return Ok(*r);
        }
        let loc = e.to_location();
        let res: Result<TypeNodeId, Vec<Error>> = match &e.to_expr() {
            Expr::Literal(l) => Self::infer_type_literal(l, loc).map_err(|e| vec![e]),
            Expr::Tuple(e) => {
                if e.is_empty() {
                    Ok(Type::Primitive(PType::Unit).into_id_with_location(loc))
                } else {
                    Ok(Type::Tuple(self.infer_vec(e.as_slice())?).into_id_with_location(loc))
                }
            }
            Expr::ArrayLiteral(e) => {
                let elem_types = self.infer_vec(e.as_slice())?;
                let first = elem_types
                    .first()
                    .copied()
                    .unwrap_or_else(|| self.gen_intermediate_type_with_location(loc.clone()));
                //todo:collect multiple errors
                let elem_t = elem_types
                    .iter()
                    .try_fold(first, |acc, t| self.unify_types(acc, *t).map(|rel| *t))?;

                Ok(Type::Array(elem_t).into_id_with_location(loc.clone()))
            }
            Expr::ArrayAccess(e, idx) => {
                let arr_t = self.infer_type_unwrapping(*e);
                let loc_e = e.to_location();
                let idx_t = self.infer_type_unwrapping(*idx);
                let loc_i = idx.to_location();

                let elem_t = self.gen_intermediate_type_with_location(loc_e.clone());

                let rel1 = self.unify_types(
                    idx_t,
                    Type::Primitive(PType::Numeric).into_id_with_location(loc_i),
                );
                let rel2 = self.unify_types(
                    Type::Array(elem_t).into_id_with_location(loc_e.clone()),
                    arr_t,
                );
                self.merge_rel_result(rel1, rel2, arr_t, idx_t)?;
                Ok(elem_t)
            }
            Expr::Proj(e, idx) => {
                let tup = self.infer_type_unwrapping(*e);
                // we directly inspect if the intermediate type is a tuple or not.
                // this is because we can not infer the number of fields in the tuple from the fields access expression.
                // This rule will be loosened when structural subtyping is implemented.
                let vec_to_ans = |vec: &[_]| {
                    if vec.len() < *idx as usize {
                        Err(vec![Error::IndexOutOfRange {
                            len: vec.len() as u16,
                            idx: *idx as u16,
                            loc: loc.clone(),
                        }])
                    } else {
                        Ok(vec[*idx as usize])
                    }
                };
                match tup.to_type() {
                    Type::Tuple(vec) => vec_to_ans(&vec),
                    Type::Intermediate(tv) => {
                        let tv = tv.read().unwrap();
                        if let Some(parent) = tv.parent {
                            match parent.to_type() {
                                Type::Tuple(vec) => vec_to_ans(&vec),
                                _ => Err(vec![Error::IndexForNonTuple(loc, tup)]),
                            }
                        } else {
                            Err(vec![Error::IndexForNonTuple(loc, tup)])
                        }
                    }
                    _ => Err(vec![Error::IndexForNonTuple(loc, tup)]),
                }
            }
            Expr::RecordLiteral(kvs) | Expr::ImcompleteRecord(kvs) => {
                let duplicate_keys = kvs
                    .iter()
                    .map(|RecordField { name, .. }| *name)
                    .duplicates();
                if duplicate_keys.clone().count() > 0 {
                    Err(vec![Error::DuplicateKeyInRecord {
                        key: duplicate_keys.collect(),
                        loc,
                    }])
                } else {
                    let kts: Vec<_> = kvs
                        .iter()
                        .map(|RecordField { name, expr }| {
                            let ty = self.infer_type_unwrapping(*expr);
                            RecordTypeField {
                                key: *name,
                                ty,
                                has_default: true,
                            }
                        })
                        .collect();
                    Ok(Type::Record(kts).into_id_with_location(loc))
                }
            }
            Expr::RecordUpdate(_, _) => {
                // RecordUpdate should never reach type inference as it gets expanded
                // to Block/Let/Assign expressions during syntax sugar conversion in convert_pronoun.rs
                unreachable!("RecordUpdate should be expanded before type inference")
            }
            Expr::FieldAccess(expr, field) => {
                let et = self.infer_type_unwrapping(*expr);
                log::trace!("field access {} : {}", field, et.to_type());
                self.infer_field_access(et, *field, loc)
            }
            Expr::Feed(id, body) => {
                //todo: add span to Feed expr for keeping the location of `self`.
                let feedv = self.gen_intermediate_type_with_location(loc);

                self.env.add_bind(&[(*id, (feedv, self.stage))]);
                let bty = self.infer_type_unwrapping(*body);
                let _rel = self.unify_types(bty, feedv)?;
                if bty.to_type().contains_function() {
                    Err(vec![Error::NonPrimitiveInFeed(body.to_location())])
                } else {
                    Ok(bty)
                }
            }
            Expr::Lambda(p, rtype, body) => {
                let mut scoped_types = p
                    .iter()
                    .map(|id| id.ty)
                    .filter(|ty| ty.to_type() != Type::Unknown)
                    .collect::<Vec<_>>();
                rtype.iter().copied().for_each(|ty| scoped_types.push(ty));
                self.with_explicit_type_param_scope_from_types(&scoped_types, |this| {
                    this.env.extend();
                    let lambda_res = (|| -> Result<TypeNodeId, Vec<Error>> {
                        this.instantiated_map.clear();
                        let dup = p.iter().duplicates_by(|id| id.id).map(|id| {
                            let loc = Location::new(id.to_span(), this.file_path.clone());
                            (id.id, loc)
                        });
                        if dup.clone().count() > 0 {
                            return Err(vec![Error::DuplicateKeyInParams(dup.collect())]);
                        }
                        let pvec = p
                            .iter()
                            .map(|id| {
                                let annotated_ty =
                                    this.convert_unknown_to_intermediate(id.ty, id.ty.to_loc());
                                let annotated_ty = this.resolve_type_alias(annotated_ty);
                                let ity = this.instantiate(annotated_ty);
                                this.env.add_bind(&[(id.id, (ity, this.stage))]);
                                RecordTypeField {
                                    key: id.id,
                                    ty: ity,
                                    has_default: id.default_value.is_some(),
                                }
                            })
                            .collect::<Vec<_>>();
                        let ptype = if pvec.is_empty() {
                            Type::Primitive(PType::Unit).into_id_with_location(loc.clone())
                        } else if pvec.len() == 1 {
                            pvec[0].ty
                        } else {
                            Type::Record(pvec).into_id_with_location(loc.clone())
                        };
                        let bty = if let Some(r) = rtype {
                            let annotated_ret =
                                this.convert_unknown_to_intermediate(*r, r.to_loc());
                            let annotated_ret = this.resolve_type_alias(annotated_ret);
                            let expected_ret = this.instantiate(annotated_ret);
                            let bty = this.infer_type_unwrapping(*body);
                            let _rel = this.unify_types(expected_ret, bty)?;
                            bty
                        } else {
                            this.infer_type_unwrapping(*body)
                        };
                        this.instantiated_map.clear();
                        Ok(Type::Function {
                            arg: ptype,
                            ret: bty,
                        }
                        .into_id_with_location(e.to_location()))
                    })();
                    this.env.to_outer();
                    this.instantiated_map.clear();
                    lambda_res
                })
            }
            Expr::Let(tpat, body, then) => {
                let default_types = self.infer_all_default_types(*body);
                let bodyt = self.infer_type_levelup(*body);

                let loc_p = tpat.to_loc();
                let loc_b = body.to_location();

                // Check for private type leak in public function declarations
                // Use the original type before resolution to catch TypeAlias references
                if let Pattern::Single(name) = &tpat.pat {
                    log::trace!(
                        "Checking private type leak for Let binding: {}",
                        name.as_str()
                    );
                    log::trace!("Original type before resolution: {:?}", tpat.ty.to_type());
                    self.check_private_type_leak(*name, tpat.ty, loc_p.clone());
                }

                let pat_t = self.with_explicit_type_param_scope_from_types(&[tpat.ty], |this| {
                    this.bind_pattern((tpat.clone(), loc_p), (bodyt, loc_b))
                });
                let _pat_t = self.unwrap_result(pat_t);
                if let Pattern::Single(name) = &tpat.pat {
                    self.register_all_default_types(*name, default_types);
                }
                match then {
                    Some(e) => self.infer_type(*e),
                    None => Ok(Type::Primitive(PType::Unit).into_id_with_location(loc)),
                }
            }
            Expr::LetRec(id, body, then) => {
                let body_expr = *body;
                let default_types = self.infer_all_default_types(body_expr);
                let mut scoped_types = vec![id.ty];
                if let Expr::Lambda(params, rtype, _) = body_expr.to_expr() {
                    params
                        .iter()
                        .filter(|param| param.ty.to_type() != Type::Unknown)
                        .for_each(|param| scoped_types.push(param.ty));
                    rtype.iter().copied().for_each(|ret| scoped_types.push(ret));
                }

                self.with_explicit_type_param_scope_from_types(&scoped_types, |this| {
                    let idt = this.provisional_letrec_binding_type(id, body_expr, loc.clone());
                    this.env.add_bind(&[(id.id, (idt, this.stage))]);
                    //polymorphic inference is not allowed in recursive function.

                    let bodyt = this.infer_type_levelup(body_expr);

                    let _res = this.unify_types(idt, bodyt);

                    // Check if public function leaks private type in its declared signature
                    this.check_private_type_leak(id.id, id.ty, loc.clone());
                });
                self.register_all_default_types(id.id, default_types);

                match then {
                    Some(e) => self.infer_type(*e),
                    None => Ok(Type::Primitive(PType::Unit).into_id_with_location(loc)),
                }
            }
            Expr::Assign(assignee, expr) => {
                match assignee.to_expr() {
                    Expr::Var(name) => {
                        let assignee_t =
                            self.unwrap_result(self.lookup(name, loc).map_err(|e| vec![e]));
                        let e_t = self.infer_type_unwrapping(*expr);
                        let _rel = self.unify_types(assignee_t, e_t)?;
                        // Record the type of the assignee node: MIR generation needs it to
                        // convert the assigned value after the local scope is gone.
                        let _ = self.infer_type(*assignee);
                        Ok(unit!())
                    }
                    Expr::FieldAccess(record, field_name) => {
                        // Handle field assignment: record.field = value
                        let _record_type = self.infer_type_unwrapping(record);
                        let value_type = self.infer_type_unwrapping(*expr);
                        let field_type = self.infer_type_unwrapping(*assignee);
                        let _rel = self.unify_types(field_type, value_type)?;
                        Ok(unit!())
                    }
                    Expr::ArrayAccess(_, _) => {
                        unimplemented!("Assignment to array is not implemented yet.")
                    }
                    _ => {
                        // This should be caught by parser, but add a generic error just in case
                        Err(vec![Error::VariableNotFound(
                            "invalid_assignment_target".to_symbol(),
                            loc.clone(),
                        )])
                    }
                }
            }
            Expr::Then(e, then) => {
                let _ = self.infer_type(*e)?;
                then.map_or(Ok(unit!()), |t| self.infer_type(t))
            }
            Expr::Var(name) => {
                // First check if this is a constructor from a user-defined sum type
                if let Some(constructor_info) = self.constructor_env.get(name) {
                    if let Some(payload_ty) = constructor_info.payload_type {
                        // Constructor with payload: type is `payload_type -> sum_type`
                        let fn_type = Type::Function {
                            arg: payload_ty,
                            ret: constructor_info.sum_type,
                        }
                        .into_id_with_location(loc.clone());
                        return Ok(fn_type);
                    } else {
                        // Constructor without payload: type is the sum type itself
                        return Ok(constructor_info.sum_type);
                    }
                }
                // Aliases and wildcards are already resolved by convert_qualified_names
                let res = self.unwrap_result(self.lookup(*name, loc).map_err(|e| vec![e]));
                Ok(self.instantiate_fresh(res))
            }
            Expr::QualifiedVar(path) => {
                unreachable!("Qualified Var should be removed in the previous step.")
            }
            Expr::Apply(fun, callee) => {
                let loc_f = fun.to_location();

                if let Some(ret_ty) = self.infer_all_defaults_call(*fun, callee)? {
                    // MIR generation asks for this type again after the scope is gone.
                    self.result_memo.insert(e.0, ret_ty);
                    return Ok(ret_ty);
                }

                if callee.len() == 2 && self.try_get_tuple_arithmetic_binop_label(*fun).is_some() {
                    let lhs_ty = self.infer_type_unwrapping(callee[0]);
                    let rhs_ty = self.infer_type_unwrapping(callee[1]);
                    let lhs_is_tuple = matches!(
                        self.resolve_for_tuple_binop(lhs_ty).to_type(),
                        Type::Tuple(_)
                    );
                    let rhs_is_tuple = matches!(
                        self.resolve_for_tuple_binop(rhs_ty).to_type(),
                        Type::Tuple(_)
                    );
                    if lhs_is_tuple || rhs_is_tuple {
                        return self.infer_tuple_arithmetic_binop_type(
                            lhs_ty,
                            rhs_ty,
                            loc_f.clone(),
                        );
                    }
                }

                if callee.len() == 1 {
                    let fnl = self.infer_type_unwrapping(*fun);
                    let arg_ty = self.infer_type_unwrapping(callee[0]);
                    let arg_is_tuple = matches!(
                        self.resolve_for_tuple_binop(arg_ty).to_type(),
                        Type::Tuple(_)
                    );
                    if arg_is_tuple && self.is_numeric_to_numeric_function_for_auto_spread(fnl) {
                        return self.infer_auto_spread_type(fnl, arg_ty, loc_f.clone());
                    }

                    let try_record_default_pack = || -> Result<Option<TypeNodeId>, Vec<Error>> {
                        let accepts_all_defaults = matches!(
                            callee[0].to_expr(),
                            Expr::ImcompleteRecord(fields) if fields.is_empty()
                        );
                        let fn_ty = self.peel_to_inner(fnl);
                        let arg_ty_resolved = self.peel_to_inner(arg_ty);
                        let (fn_arg, fn_ret) = match fn_ty.to_type() {
                            Type::Function { arg, ret } => (arg, ret),
                            _ => return Ok(None),
                        };
                        let fn_arg_resolved = self.peel_to_inner(fn_arg);
                        let (param_fields, provided_fields) =
                            match (fn_arg_resolved.to_type(), arg_ty_resolved.to_type()) {
                                (Type::Record(param_fields), Type::Record(provided_fields)) => {
                                    (param_fields, provided_fields)
                                }
                                _ => return Ok(None),
                            };

                        let mut matched_any = false;
                        for param in param_fields.iter() {
                            if let Some(provided) =
                                provided_fields.iter().find(|field| field.key == param.key)
                            {
                                matched_any = true;
                                let _ = self.unify_types(param.ty, provided.ty)?;
                            } else if !param.has_default {
                                return Ok(None);
                            }
                        }

                        Ok((matched_any || accepts_all_defaults).then_some(fn_ret))
                    };

                    if let Some(ret_ty) = try_record_default_pack()? {
                        return Ok(ret_ty);
                    }
                }

                let fnl = self.infer_type_unwrapping(*fun);
                let callee_t = match callee.len() {
                    0 => Type::Primitive(PType::Unit).into_id_with_location(loc.clone()),
                    1 => self.infer_type_unwrapping(callee[0]),
                    _ => {
                        let at_vec = self.infer_vec(callee.as_slice())?;

                        let span = callee[0].to_span().start..callee.last().unwrap().to_span().end;
                        let loc = Location::new(span, self.file_path.clone());
                        Type::Tuple(at_vec).into_id_with_location(loc)
                    }
                };
                let res_t = self.gen_intermediate_type_with_location(loc);
                let fntype = Type::Function {
                    arg: callee_t,
                    ret: res_t,
                }
                .into_id_with_location(loc_f.clone());
                match self.unify_types(fnl, fntype)? {
                    Relation::Subtype => Err(vec![Error::NonSupertypeArgument {
                        location: loc_f.clone(),
                        expected: fnl,
                        found: fntype,
                    }]),
                    _ => Ok(res_t),
                }
            }
            Expr::If(cond, then, opt_else) => {
                let condt = self.infer_type_unwrapping(*cond);
                let cond_loc = cond.to_location();
                let bt = self.unify_types(
                    Type::Primitive(PType::Numeric).into_id_with_location(cond_loc),
                    condt,
                )?; //todo:boolean type
                //todo: introduce row polymophism so that not narrowing the type of `then` and `else` too much.
                let thent = self.infer_type_unwrapping(*then);
                let elset = opt_else.map_or(Type::Primitive(PType::Unit).into_id(), |e| {
                    self.infer_type_unwrapping(e)
                });
                let rel = self.unify_types(thent, elset)?;
                Ok(thent)
            }
            Expr::Block(expr) => expr.map_or(
                Ok(Type::Primitive(PType::Unit).into_id_with_location(loc)),
                |e| {
                    self.env.extend(); //block creates local scope.
                    let res = self.infer_type(e);
                    self.env.to_outer();
                    res
                },
            ),
            Expr::Escape(e) => {
                let loc_e = loc.clone();
                let prev_stage = self.stage;
                // Decrease stage for escape expression
                self.stage = prev_stage.decrement();
                log::trace!("Unstaging escape expression, stage => {:?}", self.stage);
                let res = self.infer_type_unwrapping(*e);
                // Restore previous stage regardless of saturation behavior
                self.stage = prev_stage;
                if matches!(res.get_root().to_type(), Type::Primitive(PType::Unit)) {
                    return Ok(Type::Primitive(PType::Unit).into_id_with_location(loc_e));
                }
                if !matches!(res.get_root().to_type(), Type::Code(_))
                    && res.get_root().to_type().contains_code()
                {
                    return Err(vec![Error::EscapeRequiresCodeType {
                        found: (res.get_root(), loc_e),
                    }]);
                }
                let intermediate = self.gen_intermediate_type_with_location(loc_e.clone());
                let rel = self.unify_types(
                    res,
                    Type::Code(intermediate).into_id_with_location(loc_e.clone()),
                )?;
                Ok(intermediate)
            }
            Expr::Bracket(e) => {
                let loc_e = loc.clone();
                let prev_stage = self.stage;
                // Increase stage for bracket expression
                self.stage = prev_stage.increment();
                log::trace!("Staging bracket expression, stage => {:?}", self.stage);
                let res = self.infer_type_unwrapping(*e);
                // Restore previous stage regardless of boundary behavior
                self.stage = prev_stage;
                Ok(Type::Code(res).into_id_with_location(loc_e))
            }
            Expr::Match(scrutinee, arms) => {
                // Infer type of scrutinee
                let scrut_ty = self.infer_type_unwrapping(*scrutinee);

                // Infer types of all arm bodies, handling patterns with variable bindings
                let arm_tys: Vec<TypeNodeId> = arms
                    .iter()
                    .map(|arm| {
                        match &arm.pattern {
                            crate::ast::MatchPattern::Literal(lit) => {
                                // For numeric patterns, check scrutinee is numeric
                                let pat_ty = match lit {
                                    crate::ast::Literal::Int(_) | crate::ast::Literal::Float(_) => {
                                        Type::Primitive(PType::Numeric)
                                            .into_id_with_location(loc.clone())
                                    }
                                    _ => Type::Failure.into_id_with_location(loc.clone()),
                                };
                                let _ = self.unify_types(scrut_ty, pat_ty);
                                self.infer_type_unwrapping(arm.body)
                            }
                            crate::ast::MatchPattern::Wildcard => {
                                // Wildcard matches anything
                                self.infer_type_unwrapping(arm.body)
                            }
                            crate::ast::MatchPattern::Variable(_) => {
                                // Variable pattern binds the whole value
                                // This should typically be handled by Constructor pattern
                                self.infer_type_unwrapping(arm.body)
                            }
                            crate::ast::MatchPattern::Constructor(constructor_name, binding) => {
                                // Handle constructor patterns for union types
                                // Find the type associated with this constructor in the union
                                let binding_ty = self
                                    .get_constructor_type_from_union(scrut_ty, *constructor_name);

                                if let Some(inner_pattern) = binding {
                                    // Add bindings for the inner pattern
                                    self.env.extend();
                                    self.add_pattern_bindings(inner_pattern, binding_ty);
                                    let body_ty = self.infer_type_unwrapping(arm.body);
                                    self.env.to_outer();
                                    body_ty
                                } else {
                                    self.infer_type_unwrapping(arm.body)
                                }
                            }
                            crate::ast::MatchPattern::Tuple(patterns) => {
                                // Tuple pattern in a match arm for multi-scrutinee matching
                                // The scrutinee should be a tuple and we need to bind variables
                                // from each sub-pattern
                                self.env.extend();

                                // Get the scrutinee type and check it's a tuple
                                let resolved_scrut_ty = scrut_ty.get_root().to_type();
                                if let Type::Tuple(elem_types) = resolved_scrut_ty {
                                    // Type check each pattern element against corresponding
                                    // scrutinee element
                                    for (pat, elem_ty) in patterns.iter().zip(elem_types.iter()) {
                                        self.check_pattern_against_type(pat, *elem_ty, &loc);
                                    }
                                } else {
                                    // If scrutinee is not a tuple, check each pattern against
                                    // the whole type (for error reporting)
                                    for pat in patterns.iter() {
                                        self.check_pattern_against_type(pat, scrut_ty, &loc);
                                    }
                                }

                                let body_ty = self.infer_type_unwrapping(arm.body);
                                self.env.to_outer();
                                body_ty
                            }
                        }
                    })
                    .collect();

                // Record Match expression for exhaustiveness checking after type resolution
                self.match_expressions.push((e, scrut_ty));

                if arm_tys.is_empty() {
                    Ok(Type::Primitive(PType::Unit).into_id_with_location(loc))
                } else {
                    let first = arm_tys[0];
                    for ty in arm_tys.iter().skip(1) {
                        let _ = self.unify_types(first, *ty);
                    }
                    Ok(first)
                }
            }
            _ => Ok(Type::Failure.into_id_with_location(loc)),
        };
        res.inspect(|ty| {
            self.result_memo.insert(e.0, *ty);
        })
    }
    fn infer_type_unwrapping(&mut self, e: ExprNodeId) -> TypeNodeId {
        match self.infer_type(e) {
            Ok(t) => t,
            Err(err) => {
                let failure_ty = Type::Failure
                    .into_id_with_location(Location::new(e.to_span(), self.file_path.clone()));
                self.errors.extend(err);
                self.result_memo.insert(e.0, failure_ty);
                failure_ty
            }
        }
    }

    /// Check if a match expression is exhaustive
    /// Returns a list of missing constructor names if not exhaustive
    fn check_match_exhaustiveness(
        &self,
        scrutinee_ty: TypeNodeId,
        arms: &[crate::ast::MatchArm],
    ) -> Option<Vec<Symbol>> {
        // Get all constructors required for the scrutinee type
        let required_constructors = self.get_all_constructors(scrutinee_ty);

        // If there are no constructors (e.g., primitive types), no exhaustiveness check needed
        if required_constructors.is_empty() {
            return None;
        }

        // Check if there's a wildcard pattern (covers everything)
        let has_wildcard = arms.iter().any(|arm| {
            matches!(
                &arm.pattern,
                crate::ast::MatchPattern::Wildcard
                    | crate::ast::MatchPattern::Variable(_)
                    | crate::ast::MatchPattern::Tuple(_)
            )
        });

        // If there's a wildcard, the match is exhaustive
        if has_wildcard {
            return None;
        }

        // Collect constructors covered by patterns (only Constructor patterns contribute)
        let covered_constructors: Vec<Symbol> = arms
            .iter()
            .filter_map(|arm| {
                if let crate::ast::MatchPattern::Constructor(name, _) = &arm.pattern {
                    Some(*name)
                } else {
                    None
                }
            })
            .collect();

        // Find missing constructors
        let missing: Vec<Symbol> = required_constructors
            .into_iter()
            .filter(|req| !covered_constructors.contains(req))
            .collect();

        if missing.is_empty() {
            None
        } else {
            Some(missing)
        }
    }

    /// Get all constructor names for a type
    /// For union types like `float | string`, returns ["float", "string"]
    /// For UserSum types, returns all constructor names
    fn get_all_constructors(&self, ty: TypeNodeId) -> Vec<Symbol> {
        // First resolve type aliases, then substitute intermediate types
        let resolved = self.resolve_type_alias(ty);
        let substituted = Self::substitute_type(resolved);

        match substituted.to_type() {
            Type::Union(variants) => {
                // For union types, get the constructor name for each variant
                variants
                    .iter()
                    .filter_map(|v| {
                        let v_resolved = Self::substitute_type(*v);
                        Self::type_constructor_name(&v_resolved.to_type())
                    })
                    .collect()
            }
            Type::UserSum { name: _, variants } => {
                // For UserSum types, collect all constructor names
                variants.iter().map(|(name, _)| *name).collect()
            }
            _ => {
                // For non-union/sum types, no constructors to check
                Vec::new()
            }
        }
    }

    /// Check exhaustiveness for all recorded Match expressions
    /// This should be called after type resolution (substitute_all_intermediates)
    pub fn check_all_match_exhaustiveness(&mut self) {
        let match_expressions = std::mem::take(&mut self.match_expressions);

        let errors: Vec<_> = match_expressions
            .into_iter()
            .filter_map(|(match_expr, scrut_ty)| {
                if let Expr::Match(_scrutinee, arms) = &match_expr.to_expr() {
                    let resolved_scrut_ty = self.resolve_type_alias(scrut_ty);
                    let substituted_scrut_ty = Self::substitute_type(resolved_scrut_ty);

                    self.check_match_exhaustiveness(substituted_scrut_ty, arms)
                        .map(|missing| Error::NonExhaustiveMatch {
                            missing_constructors: missing,
                            location: match_expr.to_location(),
                        })
                } else {
                    None
                }
            })
            .collect();

        self.errors.extend(errors);
    }
}

pub fn infer_root(
    e: ExprNodeId,
    builtin_types: &[(Symbol, TypeNodeId)],
    file_path: PathBuf,
    type_declarations: Option<&crate::ast::program::TypeDeclarationMap>,
    type_aliases: Option<&crate::ast::program::TypeAliasMap>,
    module_info: Option<crate::ast::program::ModuleInfo>,
) -> InferContext {
    use std::sync::atomic::{AtomicUsize, Ordering};
    static INFER_ROOT_COUNTER: AtomicUsize = AtomicUsize::new(0);
    let call_id = INFER_ROOT_COUNTER.fetch_add(1, Ordering::Relaxed);
    let mut ctx = InferContext::new(
        builtin_types,
        file_path.clone(),
        type_declarations,
        type_aliases,
        module_info,
    );
    ctx.infer_root_id = call_id;
    let _t = ctx
        .infer_type(e)
        .unwrap_or(Type::Failure.into_id_with_location(e.to_location()));
    ctx.substitute_all_intermediates();
    ctx.check_all_match_exhaustiveness();
    ctx
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::interner::ToSymbol;
    use crate::types::Type;
    use crate::utils::metadata::{Location, Span};

    fn create_test_context() -> InferContext {
        InferContext::new(&[], PathBuf::from("test"), None, None, None)
    }

    fn create_test_location() -> Location {
        Location::new(Span { start: 0, end: 0 }, PathBuf::from("test"))
    }

    #[test]
    fn test_stage_mismatch_detection() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Define a variable 'x' at stage 0
        let var_name = "x".to_symbol();
        let var_type =
            Type::Primitive(crate::types::PType::Numeric).into_id_with_location(loc.clone());
        ctx.env
            .add_bind(&[(var_name, (var_type, EvalStage::Stage(0)))]);

        // Try to look it up from stage 0 - should succeed
        ctx.stage = EvalStage::Stage(0);
        let result = ctx.lookup(var_name, loc.clone());
        assert!(
            result.is_ok(),
            "Looking up variable from same stage should succeed"
        );

        // Try to look it up from stage 1 - should fail with stage mismatch
        ctx.stage = EvalStage::Stage(1);
        let result = ctx.lookup(var_name, loc.clone());
        assert!(
            result.is_err(),
            "Looking up variable from different stage should fail"
        );

        if let Err(Error::StageMismatch {
            variable,
            expected_stage,
            found_stage,
            ..
        }) = result
        {
            assert_eq!(variable, var_name);
            assert_eq!(expected_stage, EvalStage::Stage(1));
            assert_eq!(found_stage, EvalStage::Stage(0));
        } else {
            panic!("Expected StageMismatch error, got: {result:?}");
        }
    }

    #[test]
    fn test_persistent_stage_access() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Define a variable at Persistent stage
        let var_name = "persistent_var".to_symbol();
        let var_type =
            Type::Primitive(crate::types::PType::Numeric).into_id_with_location(loc.clone());
        ctx.env
            .add_bind(&[(var_name, (var_type, EvalStage::Persistent))]);

        // Try to access from different stages - should all succeed
        for stage in [0, 1, 2] {
            ctx.stage = EvalStage::Stage(stage);
            let result = ctx.lookup(var_name, loc.clone());
            assert!(
                result.is_ok(),
                "Persistent stage variables should be accessible from stage {stage}"
            );
        }
    }

    #[test]
    fn test_same_stage_access() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Define variables at different stages
        for stage in [0, 1, 2] {
            let var_name = format!("var_stage_{stage}").to_symbol();
            let var_type =
                Type::Primitive(crate::types::PType::Numeric).into_id_with_location(loc.clone());
            ctx.env
                .add_bind(&[(var_name, (var_type, EvalStage::Stage(stage)))]);
        }

        // Each variable should only be accessible from its own stage
        for stage in [0, 1, 2] {
            ctx.stage = EvalStage::Stage(stage);
            let var_name = format!("var_stage_{stage}").to_symbol();
            let result = ctx.lookup(var_name, loc.clone());
            assert!(
                result.is_ok(),
                "Variable should be accessible from its own stage {stage}"
            );

            // Should not be accessible from other stages
            for other_stage in [0, 1, 2] {
                if other_stage != stage {
                    ctx.stage = EvalStage::Stage(other_stage);
                    let result = ctx.lookup(var_name, loc.clone());
                    assert!(
                        result.is_err(),
                        "Variable from stage {stage} should not be accessible from stage {other_stage}",
                    );
                }
            }
        }
    }

    #[test]
    fn test_stage_transitions_bracket_escape() {
        let mut ctx = create_test_context();

        // Test that stage transitions work correctly
        assert_eq!(ctx.stage, EvalStage::Stage(0), "Initial stage should be 0");

        // Simulate bracket behavior - stage increment
        ctx.stage = ctx.stage.increment();
        assert_eq!(
            ctx.stage,
            EvalStage::Stage(1),
            "Stage should increment to 1 in bracket"
        );

        // Simulate escape behavior - stage decrement
        ctx.stage = ctx.stage.decrement();
        assert_eq!(
            ctx.stage,
            EvalStage::Stage(0),
            "Stage should decrement back to 0 after escape"
        );
    }

    #[test]
    fn test_multi_stage_environment() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Create nested scope with different stages
        ctx.env.extend(); // Create new scope

        // Add variable at stage 0
        let var_stage0 = "x".to_symbol();
        let var_type =
            Type::Primitive(crate::types::PType::Numeric).into_id_with_location(loc.clone());
        ctx.stage = EvalStage::Stage(0);
        ctx.env
            .add_bind(&[(var_stage0, (var_type, EvalStage::Stage(0)))]);

        ctx.env.extend(); // Create another scope

        // Add variable with same name at stage 1
        let var_stage1 = "x".to_symbol(); // Same name, different stage
        ctx.stage = EvalStage::Stage(1);
        ctx.env
            .add_bind(&[(var_stage1, (var_type, EvalStage::Stage(1)))]);

        // Test lookups from different stages
        ctx.stage = EvalStage::Stage(0);
        let result = ctx.lookup(var_stage0, loc.clone());
        assert!(
            result.is_err(),
            "Stage 0 variable should not be accessible from nested stage 0 context due to shadowing"
        );

        ctx.stage = EvalStage::Stage(1);
        let result = ctx.lookup(var_stage1, loc.clone());
        assert!(
            result.is_ok(),
            "Stage 1 variable should be accessible from stage 1"
        );

        ctx.stage = EvalStage::Stage(0);
        let result = ctx.lookup(var_stage1, loc.clone());
        assert!(
            result.is_err(),
            "Stage 1 variable should not be accessible from stage 0"
        );

        // Clean up scopes
        ctx.env.to_outer();
        ctx.env.to_outer();
    }

    #[test]
    fn test_qualified_var_mangling() {
        use crate::compiler;

        let src = r#"
mod mymath {
    pub fn add(x, y) {
        x + y
    }
}

fn dsp() {
    mymath::add(1.0, 2.0)
}
"#;
        // Use the compiler context to process the code through the full pipeline
        // (which includes convert_qualified_names before type checking)
        let empty_ext_fns: Vec<compiler::ExtFunTypeInfo> = vec![];
        let empty_macros: Vec<Box<dyn crate::plugin::MacroFunction>> = vec![];
        let ctx = compiler::Context::new(
            empty_ext_fns,
            empty_macros,
            Some(std::path::PathBuf::from("test")),
            compiler::Config::default(),
        );
        let result = ctx.emit_mir(src);

        // Check for compilation errors
        assert!(result.is_ok(), "Compilation failed: {:?}", result.err());
    }

    #[test]
    fn test_qualified_var_mir_generation() {
        use crate::compiler;

        let src = r#"
mod mymath {
    pub fn add(x, y) {
        x + y
    }
}

fn dsp() {
    mymath::add(1.0, 2.0)
}
"#;
        // Use the compiler context to generate MIR
        let empty_ext_fns: Vec<compiler::ExtFunTypeInfo> = vec![];
        let empty_macros: Vec<Box<dyn crate::plugin::MacroFunction>> = vec![];
        let ctx = compiler::Context::new(
            empty_ext_fns,
            empty_macros,
            Some(std::path::PathBuf::from("test")),
            compiler::Config::default(),
        );
        let result = ctx.emit_mir(src);

        // Check for compilation errors
        assert!(result.is_ok(), "MIR generation failed: {:?}", result.err());
    }

    #[test]
    fn test_macro_return_record_missing_field_reports_type_error() {
        use crate::compiler;

        let src = r#"
pub type alias Note = {v:float, gate:float}

#stage(macro)
fn make_note()->`Note{
    `({v = 60.0, gate = 1.0})
}

fn dsp(){
    let note = make_note!()
    note.val
}
"#;

        let empty_ext_fns: Vec<compiler::ExtFunTypeInfo> = vec![];
        let empty_macros: Vec<Box<dyn crate::plugin::MacroFunction>> = vec![];
        let ctx = compiler::Context::new(
            empty_ext_fns,
            empty_macros,
            Some(std::path::PathBuf::from("test")),
            compiler::Config::default(),
        );
        let result = ctx.emit_mir(src);

        assert!(
            result.is_err(),
            "Compilation should fail for missing record field access"
        );

        let errors = result.err().unwrap();
        // NOTE:
        // Depending on current inference order, this scenario reports either a
        // direct missing-field diagnostic (`Field "val"`) or the more general
        // non-record access error. Both indicate the intended regression is
        // caught: accessing `note.val` is a type error.
        assert!(
            errors.iter().any(|e| {
                let message = e.get_message();
                message.contains("Field \"val\"")
                    || message.contains("Field access for non-record variable")
            }),
            "Expected field access type error for \"val\", got: {:?}",
            errors.iter().map(|e| e.get_message()).collect::<Vec<_>>()
        );
    }

    #[test]
    fn test_recursive_function_preserves_record_array_width_from_param_annotation() {
        use crate::compiler;
        use crate::plugin;

        let src = r#"
pub type alias Arc = {start:float, end:float}
pub type alias Event = {arc:Arc, active:Arc, val:float}

fn value_at_phase(events:[Event], phase:float, current:float)->float{
    if (len(events) > 0.0){
        let (head,rest) = events |> split_head
        if (phase >= head.arc.start){
            value_at_phase(rest, phase, head.val)
        }else{
            current
        }
    }else{
        current
    }
}

fn dsp(){
    let events = [{
        arc = {start = 0.0, end = 1.0},
        active = {start = 0.0, end = 1.0},
        val = 1.0,
    }]
    value_at_phase(events, 0.0, 0.0)
}
"#;

        let ext_fns =
            plugin::get_extfun_types(&[plugin::get_builtin_fns_as_plugins()]).collect::<Vec<_>>();
        let macros = plugin::get_macro_functions(&[plugin::get_builtin_fns_as_plugins()])
            .collect::<Vec<_>>();
        let ctx = compiler::Context::new(
            ext_fns,
            macros,
            Some(std::path::PathBuf::from("test")),
            compiler::Config::default(),
        );
        let result = ctx.emit_mir(src);

        assert!(result.is_ok(), "MIR generation failed: {:?}", result.err());

        let mir = result.unwrap();
        let printed = format!("{mir}");
        let signature_line = printed
            .lines()
            .find(|line| line.starts_with("fn value_at_phase ["))
            .expect("value_at_phase should be present in MIR");

        assert!(
            signature_line.contains("active") && signature_line.contains("end:number"),
            "record-array parameter width should keep full Event shape, got: {signature_line}"
        );
        assert!(
            printed.contains("split_head$arity5"),
            "split_head should specialize for full Event width, got MIR:\n{printed}"
        );
    }

    #[test]
    fn test_imported_staging_preserves_record_array_width() {
        use crate::compiler;
        use crate::plugin;
        use std::fs;

        let fixture_root = crate::test_utils::create_test_tmp_dir("staging_import_record_array");
        let fixture_lib_dir = fixture_root.join("lib");
        let fixture_main = fixture_root.join("main.mmm");
        let fixture_module = fixture_lib_dir.join("pattern_like.mmm");

        fs::create_dir_all(&fixture_lib_dir).expect("fixture lib dir should be created");
        fs::write(
            &fixture_module,
            r#"
use osc::phasor

pub type alias Arc = {start:float, end:float}
pub type alias Event = {arc:Arc, active:Arc, val:float}

#stage(main)
fn value_at_phase(events:[Event], phase:float, current:float)->float{
    if ((events |> len) > 0.0){
        let (head,rest) = events |> split_head
        if (phase >= head.arc.start){
            value_at_phase(rest, phase, head.val)
        }else{
            current
        }
    }else{
        current
    }
}

#stage(macro)
pub fn run_value()->`float{
    let events = [{
        arc = {start = 0.0, end = 1.0},
        active = {start = 0.0, end = 1.0},
        val = 60.0,
    }]
    `{
        let phase = phasor(0.5, 0.0)
        let v = value_at_phase($(events |> lift), phase, 0.0)
        v
    }
}
"#,
        )
        .expect("fixture module should be written");
        fs::write(
            &fixture_main,
            r#"
use pattern_like::*

fn dsp(){
    let value = run_value!()
    (value, value)
}
"#,
        )
        .expect("fixture main should be written");

        let src = fs::read_to_string(&fixture_main).expect("fixture main should be readable");
        let (_ast, module_info, parse_errs) =
            crate::compiler::parser::parse_to_expr(&src, Some(fixture_main.clone()));
        assert!(parse_errs.is_empty(), "fixture should parse cleanly");
        assert!(
            module_info
                .type_aliases
                .keys()
                .any(|name| name.as_str() == "pattern_like$Event"),
            "imported module type aliases should contain pattern_like$Event, got: {:?}",
            module_info
                .type_aliases
                .keys()
                .map(|name| name.as_str().to_string())
                .collect::<Vec<_>>()
        );
        let ext_fns =
            plugin::get_extfun_types(&[plugin::get_builtin_fns_as_plugins()]).collect::<Vec<_>>();
        let macros = plugin::get_macro_functions(&[plugin::get_builtin_fns_as_plugins()])
            .collect::<Vec<_>>();
        let ctx = compiler::Context::new(
            ext_fns,
            macros,
            Some(fixture_main.clone()),
            compiler::Config::default(),
        );
        let result = ctx.emit_mir(&src);

        assert!(result.is_ok(), "MIR generation failed: {:?}", result.err());

        let printed = format!("{}", result.unwrap());
        let signature_line = printed
            .lines()
            .find(|line| line.starts_with("fn pattern_like$value_at_phase ["))
            .expect("imported value_at_phase should be present in MIR");

        assert!(
            signature_line.contains("active") && signature_line.contains("end:number"),
            "imported staged record-array parameter width should keep full Event shape, got: {signature_line}"
        );
        assert!(
            printed.contains("split_head$arity5"),
            "imported staged split_head should specialize for full Event width, got MIR:\n{printed}"
        );
        fs::remove_dir_all(fixture_root).expect("fixture dir should be removed");
    }

    #[test]
    fn test_empty_tuple_literal_is_inferred_as_unit() {
        let mut ctx = create_test_context();
        let loc = create_test_location();
        let expr = crate::ast::Expr::Tuple(vec![]).into_id(loc);

        let ty = ctx.infer_type(expr).expect("type inference should succeed");
        let ty = InferContext::substitute_type(ty);

        assert!(
            matches!(ty.to_type(), Type::Primitive(crate::types::PType::Unit)),
            "empty tuple literal should infer to unit, got {:?}",
            ty.to_type()
        );
    }

    #[test]
    fn test_let_with_no_then_clause_is_unit() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Create: let x = 1.0;  (no then clause)
        let pat = TypedPattern::new(
            Pattern::Single("x".to_symbol()),
            Type::Unknown.into_id_with_location(loc.clone()),
        );
        let body = crate::ast::Expr::Literal(crate::ast::Literal::Float("1.0".to_symbol()))
            .into_id(loc.clone());
        let let_expr = crate::ast::Expr::Let(pat, body, None).into_id(loc);

        let ty = ctx
            .infer_type(let_expr)
            .expect("type inference should succeed");
        let ty = InferContext::substitute_type(ty);

        assert!(
            matches!(ty.to_type(), Type::Primitive(crate::types::PType::Unit)),
            "let with no then clause should infer to unit, got {:?}",
            ty.to_type()
        );
    }

    #[test]
    fn test_lambda_with_let_body_has_unit_return_type() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Create lambda with Let body: || { let x = 1.0; }
        let pat = TypedPattern::new(
            Pattern::Single("x".to_symbol()),
            Type::Unknown.into_id_with_location(loc.clone()),
        );
        let body_lit = crate::ast::Expr::Literal(crate::ast::Literal::Float("1.0".to_symbol()))
            .into_id(loc.clone());
        let body = crate::ast::Expr::Let(pat, body_lit, None).into_id(loc.clone());

        let lambda = crate::ast::Expr::Lambda(vec![], None, body).into_id(loc);

        let ty = ctx
            .infer_type(lambda)
            .expect("type inference should succeed");
        let ty = InferContext::substitute_type(ty);

        match ty.to_type() {
            Type::Function { arg: _, ret } => {
                let ret_resolved = InferContext::substitute_type(ret);
                assert!(
                    matches!(ret_resolved.to_type(), Type::Primitive(PType::Unit)),
                    "lambda body is Let with no then, should return unit, got {:?}",
                    ret_resolved.to_type()
                );
            }
            _ => panic!("Expected lambda type, got {:?}", ty.to_type()),
        }
    }

    #[test]
    fn test_lambda_with_nested_let_multiple_statements() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Create lambda body: let x = 1.0; let y = 2.0;
        // This is parsed as: Let(x, 1.0, Some(Let(y, 2.0, None)))
        let pat_y = TypedPattern::new(
            Pattern::Single("y".to_symbol()),
            Type::Unknown.into_id_with_location(loc.clone()),
        );
        let body_y = crate::ast::Expr::Literal(crate::ast::Literal::Float("2.0".to_symbol()))
            .into_id(loc.clone());
        let inner_let = crate::ast::Expr::Let(pat_y, body_y, None).into_id(loc.clone());

        let pat_x = TypedPattern::new(
            Pattern::Single("x".to_symbol()),
            Type::Unknown.into_id_with_location(loc.clone()),
        );
        let body_x = crate::ast::Expr::Literal(crate::ast::Literal::Float("1.0".to_symbol()))
            .into_id(loc.clone());
        let outer_let = crate::ast::Expr::Let(pat_x, body_x, Some(inner_let)).into_id(loc.clone());

        let lambda = crate::ast::Expr::Lambda(vec![], None, outer_let).into_id(loc);

        let ty = ctx
            .infer_type(lambda)
            .expect("type inference should succeed");
        let ty = InferContext::substitute_type(ty);

        match ty.to_type() {
            Type::Function { arg: _, ret } => {
                let ret_resolved = InferContext::substitute_type(ret);
                assert!(
                    matches!(ret_resolved.to_type(), Type::Primitive(PType::Unit)),
                    "lambda body is Let with Let in then clause (final Let has no then), should return unit, got {:?}",
                    ret_resolved.to_type()
                );
            }
            _ => panic!("Expected lambda type, got {:?}", ty.to_type()),
        }
    }

    #[test]
    fn test_lambda_with_let_and_call_expression() {
        let mut ctx = create_test_context();
        let loc = create_test_location();

        // Build: let _ = some_call();
        // where some_call is represented as a variable reference
        let call_var = crate::ast::Expr::Var("f".to_symbol()).into_id(loc.clone());
        let call = crate::ast::Expr::Apply(call_var, vec![]).into_id(loc.clone());

        let pat = TypedPattern::new(
            Pattern::Placeholder,
            Type::Unknown.into_id_with_location(loc.clone()),
        );
        let let_expr = crate::ast::Expr::Let(pat, call, None).into_id(loc.clone());

        let lambda = crate::ast::Expr::Lambda(vec![], None, let_expr).into_id(loc);

        let ty = ctx
            .infer_type(lambda)
            .expect("type inference should succeed");
        let ty = InferContext::substitute_type(ty);

        match ty.to_type() {
            Type::Function { arg: _, ret } => {
                let ret_resolved = InferContext::substitute_type(ret);
                // Even if body has a function call, if the final expression is Let with no then,
                // the lambda should return unit
                assert!(
                    matches!(ret_resolved.to_type(), Type::Primitive(PType::Unit)),
                    "lambda body is Let(_, call(), None), should return unit, got {:?}",
                    ret_resolved.to_type()
                );
            }
            _ => panic!("Expected lambda type, got {:?}", ty.to_type()),
        }
    }
}
