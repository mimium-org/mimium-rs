use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

use super::resolve_include::resolve_include;
use super::statement::Statement;
use crate::ast::Expr;
use crate::ast::statement::into_then_expr;
use crate::interner::{ExprNodeId, Symbol, ToSymbol, TypeNodeId};
use crate::pattern::TypedId;
use crate::types::{PType, RecordTypeField, Type};
use crate::utils::error::{ReportableError, SimpleError};
use crate::utils::fileloader;
use crate::utils::metadata::{Location, Span};

use super::StageKind;

/// Visibility modifier for module members
#[derive(Clone, Debug, PartialEq, Default, Serialize, Deserialize)]
pub enum Visibility {
    #[default]
    Private,
    Public,
}

/// Qualified path for module references (e.g., modA::modB::func)
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct QualifiedPath {
    pub segments: Vec<Symbol>,
}

impl QualifiedPath {
    pub fn new(segments: Vec<Symbol>) -> Self {
        Self { segments }
    }

    pub fn single(name: Symbol) -> Self {
        Self {
            segments: vec![name],
        }
    }
}

/// Target of a use statement: single symbol, multiple symbols, or wildcard
#[derive(Clone, Debug, PartialEq)]
pub enum UseTarget {
    /// Single import: `use foo::bar`
    Single,
    /// Multiple imports: `use foo::{bar, baz}`
    Multiple(Vec<Symbol>),
    /// Wildcard import: `use foo::*`
    Wildcard,
}

/// A variant definition for user-defined sum types
#[derive(Clone, Debug, PartialEq)]
pub struct VariantDef {
    /// The name of the variant constructor
    pub name: Symbol,
    /// Optional payload type for the variant
    pub payload: Option<TypeNodeId>,
}

impl VariantDef {
    pub fn new(name: Symbol, payload: Option<TypeNodeId>) -> Self {
        Self { name, payload }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum ProgramStatement {
    FnDefinition {
        visibility: Visibility,
        name: Symbol,
        args: (Vec<TypedId>, Location),
        return_type: Option<TypeNodeId>,
        body: ExprNodeId,
    },
    StageDeclaration {
        stage: StageKind,
    },
    GlobalStatement(Statement),
    Import(Symbol),
    /// Module definition: mod name { ... } (inline) or mod name; (external file)
    ModuleDefinition {
        visibility: Visibility,
        name: Symbol,
        /// Body of the module. None means external file module (mod foo;)
        body: Option<Vec<(ProgramStatement, Span)>>,
    },
    /// Use statement: `use path::to::item`, `use path::{a, b}`, or `use path::*`
    /// Can be prefixed with `pub` for re-exporting
    UseStatement {
        /// Visibility of the re-export (pub use for re-exporting)
        visibility: Visibility,
        /// The base path (for `use foo::bar`, this is `[foo, bar]`; for `use foo::{a, b}`, this is `[foo]`)
        path: QualifiedPath,
        /// The import target type
        target: UseTarget,
    },
    /// Type alias: type Alias = BaseType
    TypeAlias {
        visibility: Visibility,
        name: Symbol,
        target_type: crate::interner::TypeNodeId,
    },
    /// Type declaration: type Name = Variant1 | Variant2 | ...
    TypeDeclaration {
        visibility: Visibility,
        name: Symbol,
        variants: Vec<VariantDef>,
        /// Whether this type was declared with `type rec` (allows recursive references)
        is_recursive: bool,
    },
    Comment(Symbol),
    DocComment(Symbol),
    Error,
}

/// Information about a type declaration, including its variants and recursion flag
#[derive(Clone, Debug, PartialEq)]
pub struct TypeDeclInfo {
    pub variants: Vec<VariantDef>,
    /// Whether this type was declared with `type rec` (allows recursive references)
    pub is_recursive: bool,
}

/// Map from type name to type declaration info
pub type TypeDeclarationMap = HashMap<Symbol, TypeDeclInfo>;
/// Map from type alias name to target type
pub type TypeAliasMap = HashMap<Symbol, crate::interner::TypeNodeId>;

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Program {
    pub statements: Vec<(ProgramStatement, Span)>,
}

/// Convert a qualified path to a mangled symbol name.
/// For example, `foo::bar::baz` becomes `foo$bar$baz`.
fn mangle_qualified_name(prefix: &[Symbol], name: Symbol) -> Symbol {
    use crate::interner::ToSymbol;
    if prefix.is_empty() {
        name
    } else {
        let path_str = prefix
            .iter()
            .map(|s| s.as_str())
            .collect::<Vec<_>>()
            .join("$");
        format!("{}${}", path_str, name.as_str()).to_symbol()
    }
}

fn is_reserved_type_param_name(name: Symbol) -> bool {
    let s = name.as_str();
    s.len() == 1 && s.as_bytes()[0].is_ascii_lowercase()
}

/// Convert a full qualified path (all segments) to a mangled symbol name.
/// For example, `[foo, bar, baz]` becomes `foo$bar$baz`.
fn mangle_qualified_path(segments: &[Symbol]) -> Symbol {
    use crate::interner::ToSymbol;
    segments
        .iter()
        .map(|s| s.as_str())
        .collect::<Vec<_>>()
        .join("$")
        .to_symbol()
}

fn external_module_filename(name: Symbol) -> String {
    format!("{}.mmm", name.as_str())
}

/// Report a `use` whose module name is already taken by a different file.
///
/// Modules loaded by `use` share one namespace for the whole program. Without this check, a file
/// that finds its own `util.mmm` would silently get the functions of the `util.mmm` loaded first.
/// Copies with the same content are accepted.
fn find_module_conflict(
    name: Symbol,
    file_path: &Path,
    span: Span,
    module_info: &ModuleInfo,
) -> Option<Box<dyn ReportableError>> {
    let loaded_path = module_info
        .external_module_paths
        .get(&mangle_qualified_name(&[], name))?;
    let (content, found_path) =
        fileloader::load_mmmlibfile(file_path.to_str()?, &external_module_filename(name)).ok()?;
    if found_path == *loaded_path
        || fileloader::load(loaded_path.to_str()?).is_ok_and(|loaded| loaded == content)
    {
        return None;
    }
    Some(Box::new(SimpleError {
        message: format!(
            "Module name \"{name}\" is used by two different files: {} is already loaded, but {} was found here. Declare it with `mod {name}` to load it as a submodule of this file",
            loaded_path.display(),
            found_path.display(),
        ),
        span: Location::new(span, file_path.to_path_buf()),
    }))
}

/// Resolve an external file module (`mod foo;` syntax).
/// Looks for `{name}.mmm` in the same directory as the current file.
fn resolve_external_module(
    name: Symbol,
    file_path: &Path,
    span: Span,
    errs: &mut Vec<Box<dyn ReportableError>>,
    module_prefix: &[Symbol],
    module_info: &mut ModuleInfo,
) -> Vec<(Statement, Location)> {
    let (imported, mut new_errs) = resolve_include(
        file_path.to_str().unwrap(),
        &external_module_filename(name),
        span,
    );
    let module_symbol = mangle_qualified_path(module_prefix);
    if new_errs.is_empty() {
        module_info
            .external_module_paths
            .insert(module_symbol, imported.resolved_path.clone());
    } else {
        module_info
            .use_check
            .incomplete_modules
            .insert(module_symbol);
    }
    errs.append(&mut new_errs);

    // Process imported program with the module prefix
    stmts_from_program_with_prefix(
        imported.program.statements,
        imported.resolved_path,
        errs,
        module_prefix,
        module_info,
    )
}

/// Map from mangled symbol name to whether it's public.
/// Only contains entries for module members (not top-level definitions).
pub type VisibilityMap = HashMap<Symbol, bool>;

/// Map from alias name to the mangled name it refers to.
/// Created from `use` statements, e.g., `use foo::bar` creates `bar -> foo$bar`.
pub type UseAliasMap = HashMap<Symbol, Symbol>;

/// Map from mangled function name to its module context (prefix).
/// Used for relative path resolution within modules.
pub type ModuleContextMap = HashMap<Symbol, Vec<Symbol>>;

/// Module-related information collected during parsing.
/// Contains visibility information for module members and use aliases.
#[derive(Clone, Debug, Default)]
pub struct ModuleInfo {
    /// Map from mangled symbol name to whether it's public (only for module members)
    pub visibility_map: VisibilityMap,
    /// Map from alias name to mangled name (from use statements)
    pub use_alias_map: UseAliasMap,
    /// Map from mangled function name to its module context (for relative path resolution)
    pub module_context_map: ModuleContextMap,
    /// List of wildcard import base paths (e.g., `use foo::*` stores "foo")
    pub wildcard_imports: Vec<Symbol>,
    /// Type declarations for user-defined sum types
    pub type_declarations: TypeDeclarationMap,
    /// Type aliases for simple type aliases
    pub type_aliases: TypeAliasMap,
    /// Loaded external modules to avoid duplicate loading when resolving `use` statements
    pub loaded_external_modules: HashSet<Symbol>,
    /// Map from mangled module name to the file it was loaded from
    pub external_module_paths: HashMap<Symbol, PathBuf>,
    /// Records used to report `use` statements that import nothing
    use_check: UseCheck,
}

/// A name or a module that a `use` statement refers to.
#[derive(Clone, Debug)]
struct UseReference {
    /// Path as written in the source
    path: Vec<Symbol>,
    /// Module in which the `use` statement is written
    module_prefix: Vec<Symbol>,
    /// Whether the path is the base of a wildcard import
    is_wildcard: bool,
    location: Location,
}

/// Records for checking `use` statements.
///
/// The check runs after all the statements are processed, because modules can
/// import each other before all of their members are known.
#[derive(Clone, Debug, Default)]
struct UseCheck {
    references: Vec<UseReference>,
    /// Mangled names of the global variables in modules, whose bindings themselves are not mangled
    module_variables: HashSet<Symbol>,
    /// Modules whose members are not fully known because of a load error or a syntax error
    incomplete_modules: HashSet<Symbol>,
    /// Pairs of a module and the base path that it re-exports with `pub use base::*`
    wildcard_reexports: Vec<(Symbol, Symbol)>,
}

impl ModuleInfo {
    pub fn new() -> Self {
        Self::default()
    }

    /// Check if the path refers to a module or a type, which can be followed by `::*`.
    fn namespace_exists(&self, path: &[Symbol]) -> bool {
        let mangled = mangle_qualified_path(path);
        self.loaded_external_modules.contains(&mangled)
            || self.type_declarations.contains_key(&mangled)
            || self.use_alias_map.contains_key(&mangled)
    }

    /// Check if the module has a variant constructor of a type declared in it.
    fn constructor_exists(&self, module: &[Symbol], name: Symbol) -> bool {
        self.type_declarations.iter().any(|(type_name, decl)| {
            let (type_module, _) = type_name.as_str().rsplit_once('$').unwrap_or_default();
            type_module == mangle_qualified_path(module).as_str()
                && decl.variants.iter().any(|variant| variant.name == name)
        })
    }

    /// Check if the path refers to anything that can be imported, regardless of its visibility.
    /// `visited` holds the paths under search, to stop at cyclic re-exports.
    fn member_exists(&self, path: &[Symbol], visited: &mut HashSet<Symbol>) -> bool {
        let mangled = mangle_qualified_path(path);
        let Some((name, module)) = path.split_last() else {
            return false;
        };
        if !visited.insert(mangled) {
            return false;
        }
        let module_symbol = mangle_qualified_path(module);
        self.visibility_map.contains_key(&mangled)
            || self.use_check.module_variables.contains(&mangled)
            || self.namespace_exists(path)
            || self.constructor_exists(module, *name)
            || self
                .use_check
                .wildcard_reexports
                .iter()
                .filter(|(reexporter, _)| *reexporter == module_symbol)
                .any(|(_, base)| {
                    let reexported = base
                        .as_str()
                        .split('$')
                        .map(|segment| segment.to_symbol())
                        .chain(std::iter::once(*name))
                        .collect::<Vec<_>>();
                    self.member_exists(&reexported, visited)
                })
    }

    /// Check if the path goes through a module whose members are not fully known.
    fn is_in_incomplete_module(&self, path: &[Symbol]) -> bool {
        (1..=path.len()).any(|len| {
            self.use_check
                .incomplete_modules
                .contains(&mangle_qualified_path(&path[..len]))
        })
    }

    /// Report the `use` statements that refer to names or modules that do not exist.
    fn check_use_references(&self) -> Vec<Box<dyn ReportableError>> {
        self.use_check
            .references
            .iter()
            .filter(|reference| {
                let relative_path = [&reference.module_prefix[..], &reference.path].concat();
                ![&reference.path, &relative_path].into_iter().any(|path| {
                    self.is_in_incomplete_module(path)
                        || if reference.is_wildcard {
                            self.namespace_exists(path)
                        } else {
                            self.member_exists(path, &mut HashSet::new())
                        }
                })
            })
            .map(|reference| -> Box<dyn ReportableError> {
                let (name, module) = reference
                    .path
                    .split_last()
                    .expect("path of a use statement must not be empty");
                let kind = if reference.is_wildcard {
                    "Module"
                } else {
                    "Member"
                };
                let module_path = module
                    .iter()
                    .map(|segment| segment.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                Box::new(SimpleError {
                    message: format!("{kind} \"{name}\" is not found in module \"{module_path}\""),
                    span: reference.location.clone(),
                })
            })
            .collect()
    }
}

/// Resolve a qualified path, trying relative resolution from current module context.
/// Returns `(mangled_name, resolved_path_segments)`.
///
/// For example, if current context is `[outer]` and path is `[inner, secret]`:
/// 1. First tries `inner$secret` (absolute path)
/// 2. If not found, tries `outer$inner$secret` (relative path from current module)
///
/// The `exists` closure should return `true` if the given mangled name exists in the environment.
pub fn resolve_qualified_path<F>(
    path_segments: &[Symbol],
    absolute_mangled: Symbol,
    current_module_context: &[Symbol],
    exists: F,
) -> (Symbol, Vec<Symbol>)
where
    F: Fn(&Symbol) -> bool,
{
    // First, try the absolute path
    if exists(&absolute_mangled) {
        return (absolute_mangled, path_segments.to_vec());
    }

    // If not found and we have a module context, try relative path
    if !current_module_context.is_empty() {
        // Build the relative path: context + path_segments
        let mut relative_path = current_module_context.to_vec();
        relative_path.extend(path_segments.iter().copied());

        let relative_mangled = relative_path
            .iter()
            .map(|s| s.as_str())
            .collect::<Vec<_>>()
            .join("$")
            .to_symbol();

        if exists(&relative_mangled) {
            return (relative_mangled, relative_path);
        }
    }

    // Return absolute path if relative resolution failed
    (absolute_mangled, path_segments.to_vec())
}

fn stmts_from_program(
    program: Program,
    file_path: PathBuf,
    errs: &mut Vec<Box<dyn ReportableError>>,
    module_info: &mut ModuleInfo,
) -> Vec<(Statement, Location)> {
    stmts_from_program_with_prefix(program.statements, file_path, errs, &[], module_info)
}

fn stmts_from_program_with_prefix(
    statements: Vec<(ProgramStatement, Span)>,
    file_path: PathBuf,
    errs: &mut Vec<Box<dyn ReportableError>>,
    module_prefix: &[Symbol],
    module_info: &mut ModuleInfo,
) -> Vec<(Statement, Location)> {
    // Track the current stage so that module/use wrappers can restore it correctly.
    let mut current_stage = StageKind::Main;
    let mut result = Vec::new();

    for (stmt, span) in statements {
        let stmts: Option<Vec<(Statement, Location)>> = match stmt {
            ProgramStatement::FnDefinition {
                visibility,
                name,
                args,
                return_type,
                body,
            } => {
                let loc = Location::new(span, file_path.clone());
                let argloc = args.1.clone();
                let argsty = args
                    .clone()
                    .0
                    .into_iter()
                    .map(RecordTypeField::from)
                    .collect::<Vec<_>>();
                let argty = match argsty.as_slice() {
                    [] => Type::Primitive(PType::Unit).into_id_with_location(argloc.clone()),
                    [arg] => arg.ty,
                    _ => Type::Record(argsty).into_id_with_location(argloc),
                };
                let fnty = Type::Function {
                    arg: argty,
                    ret: return_type.unwrap_or(Type::Unknown.into_id_with_location(loc.clone())),
                }
                .into_id_with_location(loc.clone());
                // Use mangled name if inside a module
                let mangled_name = mangle_qualified_name(module_prefix, name);
                // Track visibility for all functions (both module members and top-level)
                module_info
                    .visibility_map
                    .insert(mangled_name, visibility == Visibility::Public);
                // Track module context for relative path resolution
                if !module_prefix.is_empty() {
                    module_info
                        .module_context_map
                        .insert(mangled_name, module_prefix.to_vec());
                }
                Some(vec![(
                    Statement::LetRec(
                        TypedId::new(mangled_name, fnty),
                        Expr::Lambda(args.0, return_type, body).into_id(loc.clone()),
                    ),
                    loc,
                )])
            }
            ProgramStatement::GlobalStatement(statement) => {
                if !module_prefix.is_empty() {
                    collect_statement_bindings(&statement)
                        .into_iter()
                        .for_each(|name| {
                            module_info
                                .use_check
                                .module_variables
                                .insert(mangle_qualified_name(module_prefix, name));
                            module_info
                                .module_context_map
                                .insert(name, module_prefix.to_vec());
                        });
                }
                Some(vec![(statement, Location::new(span, file_path.clone()))])
            }
            ProgramStatement::Comment(_) | ProgramStatement::DocComment(_) => None,
            ProgramStatement::Import(filename) => {
                let (imported, mut new_errs) =
                    resolve_include(file_path.to_str().unwrap(), filename.as_str(), span.clone());
                errs.append(&mut new_errs);
                let res =
                    stmts_from_program(imported.program, imported.resolved_path, errs, module_info);
                Some(res)
            }
            ProgramStatement::StageDeclaration { stage } => {
                current_stage = stage.clone();
                Some(vec![(
                    Statement::DeclareStage(stage),
                    Location::new(span, file_path.clone()),
                )])
            }
            ProgramStatement::ModuleDefinition {
                visibility: _,
                name,
                body,
            } => {
                let module_symbol = mangle_qualified_name(module_prefix, name);
                module_info.loaded_external_modules.insert(module_symbol);

                // Flatten module contents with qualified names
                let mut new_prefix = module_prefix.to_vec();
                new_prefix.push(name);

                let inner_stmts = match body {
                    Some(inline_body) => {
                        // Inline module: mod foo { ... }
                        stmts_from_program_with_prefix(
                            inline_body,
                            file_path.clone(),
                            errs,
                            &new_prefix,
                            module_info,
                        )
                    }
                    None => {
                        // External file module: mod foo;
                        resolve_external_module(
                            name,
                            &file_path,
                            span.clone(),
                            errs,
                            &new_prefix,
                            module_info,
                        )
                    }
                };

                // Wrap module contents with stage boundary:
                // - Start with #stage(main) to isolate module from consumer's stage context
                // - End with the consumer's current stage to restore it after module processing
                let module_loc = Location::new(span, file_path.clone());
                let start_decl = (Statement::DeclareStage(StageKind::Main), module_loc.clone());
                let restore_decl = (Statement::DeclareStage(current_stage.clone()), module_loc);
                let result = [vec![start_decl], inner_stmts, vec![restore_decl]].concat();

                Some(result)
            }
            ProgramStatement::UseStatement {
                visibility,
                path,
                target,
            } => {
                let imported_stmts = if let Some(base_module) = path.segments.first().copied() {
                    let local_module_symbol = mangle_qualified_name(module_prefix, base_module);
                    let absolute_module_symbol = mangle_qualified_name(&[], base_module);
                    let is_local_submodule = !module_prefix.is_empty()
                        && module_info
                            .loaded_external_modules
                            .contains(&local_module_symbol);
                    if is_local_submodule {
                        vec![]
                    } else if module_info
                        .loaded_external_modules
                        .contains(&absolute_module_symbol)
                    {
                        errs.extend(find_module_conflict(
                            base_module,
                            &file_path,
                            span.clone(),
                            module_info,
                        ));
                        vec![]
                    } else {
                        module_info
                            .loaded_external_modules
                            .insert(absolute_module_symbol);
                        let new_prefix = vec![base_module];
                        let inner_stmts = resolve_external_module(
                            base_module,
                            &file_path,
                            span.clone(),
                            errs,
                            &new_prefix,
                            module_info,
                        );
                        let module_loc = Location::new(span.clone(), file_path.clone());
                        let start_decl =
                            (Statement::DeclareStage(StageKind::Main), module_loc.clone());
                        let restore_decl =
                            (Statement::DeclareStage(current_stage.clone()), module_loc);
                        [vec![start_decl], inner_stmts, vec![restore_decl]].concat()
                    }
                } else {
                    vec![]
                };

                process_use_statement(
                    &visibility,
                    &path,
                    &target,
                    module_prefix,
                    Location::new(span, file_path.clone()),
                    module_info,
                );
                (!imported_stmts.is_empty()).then_some(imported_stmts)
            }
            ProgramStatement::TypeAlias {
                visibility,
                name,
                target_type,
            } => {
                if is_reserved_type_param_name(name) {
                    errs.push(Box::new(SimpleError {
                        message: format!(
                            "type name '{}' is reserved for explicit type parameters (single lowercase letter)",
                            name.as_str()
                        ),
                        span: Location::new(span.clone(), file_path.clone()),
                    }));
                    continue;
                }
                // Store type alias for later use in type environment
                let mangled_name = mangle_qualified_name(module_prefix, name);
                module_info.type_aliases.insert(mangled_name, target_type);
                // Track visibility for all type aliases (both module members and top-level)
                module_info
                    .visibility_map
                    .insert(mangled_name, visibility == Visibility::Public);
                // Track module context for relative path resolution
                if !module_prefix.is_empty() {
                    module_info
                        .module_context_map
                        .insert(mangled_name, module_prefix.to_vec());
                }
                None
            }
            ProgramStatement::TypeDeclaration {
                visibility,
                name,
                variants,
                is_recursive,
            } => {
                if is_reserved_type_param_name(name) {
                    errs.push(Box::new(SimpleError {
                        message: format!(
                            "type name '{}' is reserved for explicit type parameters (single lowercase letter)",
                            name.as_str()
                        ),
                        span: Location::new(span.clone(), file_path.clone()),
                    }));
                    continue;
                }
                // Store type declaration for later use in type environment
                let mangled_name = mangle_qualified_name(module_prefix, name);
                module_info.type_declarations.insert(
                    mangled_name,
                    TypeDeclInfo {
                        variants,
                        is_recursive,
                    },
                );
                // Track visibility for type declarations
                module_info
                    .visibility_map
                    .insert(mangled_name, visibility == Visibility::Public);
                if !module_prefix.is_empty() {
                    // Track module context for relative path resolution
                    module_info
                        .module_context_map
                        .insert(mangled_name, module_prefix.to_vec());
                }
                None
            }
            ProgramStatement::Error => {
                if !module_prefix.is_empty() {
                    module_info
                        .use_check
                        .incomplete_modules
                        .insert(mangle_qualified_path(module_prefix));
                }
                Some(vec![(
                    Statement::Error,
                    Location::new(span, file_path.clone()),
                )])
            }
        };
        if let Some(stmts) = stmts {
            result.extend(stmts);
        }
    }
    result
}

fn collect_pattern_bindings(pat: &crate::pattern::Pattern, out: &mut Vec<Symbol>) {
    match pat {
        crate::pattern::Pattern::Single(name) => out.push(*name),
        crate::pattern::Pattern::Tuple(items) => {
            items.iter().for_each(|p| collect_pattern_bindings(p, out));
        }
        crate::pattern::Pattern::Record(fields) => {
            fields
                .iter()
                .for_each(|(_, p)| collect_pattern_bindings(p, out));
        }
        crate::pattern::Pattern::Placeholder | crate::pattern::Pattern::Error => {}
    }
}

fn collect_statement_bindings(stmt: &Statement) -> Vec<Symbol> {
    match stmt {
        Statement::Let(typed_pat, _) => {
            let mut symbols = vec![];
            collect_pattern_bindings(&typed_pat.pat, &mut symbols);
            symbols
        }
        Statement::LetRec(id, _) => vec![id.id],
        Statement::Single(expr) => collect_expr_bindings(*expr),
        _ => vec![],
    }
}

fn collect_expr_bindings(expr: ExprNodeId) -> Vec<Symbol> {
    match expr.to_expr() {
        Expr::Let(typed_pat, _body, then_opt) => {
            let mut symbols = vec![];
            collect_pattern_bindings(&typed_pat.pat, &mut symbols);
            if let Some(then) = then_opt {
                symbols.extend(collect_expr_bindings(then));
            }
            symbols
        }
        Expr::LetRec(id, _body, then_opt) => {
            let mut symbols = vec![id.id];
            if let Some(then) = then_opt {
                symbols.extend(collect_expr_bindings(then));
            }
            symbols
        }
        _ => vec![],
    }
}

/// Process a use statement, registering aliases in module_info.
/// - Single: `use foo::bar` → alias `bar` → `foo$bar`
/// - Multiple: `use foo::{a, b}` → alias `a` → `foo$a`, `b` → `foo$b`
/// - Wildcard: `use foo::*` → import all public members from foo
/// If visibility is Public, the imported names are re-exported as public.
fn process_use_statement(
    visibility: &Visibility,
    path: &QualifiedPath,
    target: &UseTarget,
    module_prefix: &[Symbol],
    location: Location,
    module_info: &mut ModuleInfo,
) {
    let referred_paths = match target {
        UseTarget::Multiple(names) => names
            .iter()
            .map(|name| [&path.segments[..], &[*name]].concat())
            .collect(),
        UseTarget::Single | UseTarget::Wildcard => vec![path.segments.clone()],
    };
    module_info.use_check.references.extend(
        referred_paths
            .into_iter()
            .filter(|path| !path.is_empty())
            .map(|path| UseReference {
                path,
                module_prefix: module_prefix.to_vec(),
                is_wildcard: *target == UseTarget::Wildcard,
                location: location.clone(),
            }),
    );

    let resolve_use_mangled = |segments: &[Symbol], info: &ModuleInfo| {
        let absolute_mangled = mangle_qualified_path(segments);
        let (resolved, _) =
            resolve_qualified_path(segments, absolute_mangled, module_prefix, |name| {
                info.visibility_map.contains_key(name)
                    || info.use_alias_map.contains_key(name)
                    || info.module_context_map.contains_key(name)
                    || info.type_aliases.contains_key(name)
                    || info.type_declarations.contains_key(name)
            });
        resolved
    };

    fn register_alias(
        module_info: &mut ModuleInfo,
        visibility: &Visibility,
        module_prefix: &[Symbol],
        alias_name: Symbol,
        mangled: Symbol,
    ) {
        module_info.use_alias_map.insert(alias_name, mangled);

        if *visibility == Visibility::Public {
            let exported_name = mangle_qualified_name(module_prefix, alias_name);
            module_info.visibility_map.insert(exported_name, true);
            module_info.use_alias_map.insert(exported_name, mangled);
        }
    }

    match target {
        UseTarget::Single => {
            // use foo::bar creates an alias: bar -> foo$bar
            if let Some(alias_name) = path.segments.last().copied() {
                let mangled = resolve_use_mangled(&path.segments, module_info);
                register_alias(module_info, visibility, module_prefix, alias_name, mangled);
            }
        }
        UseTarget::Multiple(names) => {
            // use foo::{bar, baz} creates:
            //   bar -> foo$bar
            //   baz -> foo$baz
            for name in names {
                let mut full_path = path.segments.clone();
                full_path.push(*name);
                let mangled = resolve_use_mangled(&full_path, module_info);
                register_alias(module_info, visibility, module_prefix, *name, mangled);
            }
        }
        UseTarget::Wildcard => {
            // use foo::* imports all public members from foo
            // We need to defer this until we know all the public members
            // For now, store the base path for later resolution
            let base_mangled = if path.segments.is_empty() {
                // use ::* at module level means import from parent (current prefix)
                module_prefix
                    .iter()
                    .map(|s| s.as_str())
                    .collect::<Vec<_>>()
                    .join("$")
            } else {
                mangle_qualified_path(&path.segments).as_str().to_string()
            };

            // Store wildcard import for later resolution
            // The key is the base path (e.g., "foo"), value is the prefix for resolving members
            module_info.wildcard_imports.push(base_mangled.to_symbol());
            if *visibility == Visibility::Public {
                // The base can be relative to the module, so both of the paths are recorded.
                let module = mangle_qualified_path(module_prefix);
                let relative_base = mangle_qualified_name(module_prefix, base_mangled.to_symbol());
                module_info
                    .use_check
                    .wildcard_reexports
                    .extend([(module, base_mangled.to_symbol()), (module, relative_base)]);
            }

            // Note: For pub use foo::*, we can't know all exported names at this point.
            // Wildcard re-exports would require a second pass or runtime resolution.
            // For now, wildcard imports with pub are stored but individual re-exports
            // need to be resolved later when the symbols are actually accessed.
        }
    }
}

pub(crate) fn expr_from_program(
    program: Program,
    file_path: PathBuf,
) -> (ExprNodeId, ModuleInfo, Vec<Box<dyn ReportableError>>) {
    let mut errs = vec![];
    let mut module_info = ModuleInfo::new();
    let stmts = stmts_from_program(program, file_path.clone(), &mut errs, &mut module_info);
    errs.extend(module_info.check_use_references());

    let res = into_then_expr(stmts.as_slice())
        .unwrap_or_else(|| Expr::Block(None).into_id_without_span());

    (res, module_info, errs)
}

#[cfg(test)]
mod use_check_tests {
    use super::*;
    use crate::compiler::parser::parse_program;

    /// Collect the messages of the errors found while modules and `use` statements are resolved.
    fn resolve_errors(source: &str) -> Vec<String> {
        let path = PathBuf::from("test.mmm");
        let (program, _) = parse_program(source, path.clone());
        let (_, _, errs) = expr_from_program(program, path);
        errs.iter().map(|err| err.get_message()).collect()
    }

    #[test]
    fn missing_member_is_reported_once_at_its_origin() {
        let errs = resolve_errors(
            "mod a { pub fn f(){ 1.0 } }\nmod b { pub use a::missing }\nuse b::missing\n",
        );
        assert_eq!(errs, ["Member \"missing\" is not found in module \"a\""]);
    }

    #[test]
    fn member_defined_after_use_is_found() {
        let errs = resolve_errors(
            "mod a {\nmod b {\nuse a::later\npub fn f(){ 1.0 }\n}\npub fn later(){ 7.0 }\n}\n",
        );
        assert!(errs.is_empty(), "{errs:?}");
    }

    #[test]
    fn private_import_is_not_a_member() {
        let errs = resolve_errors(
            "mod a { pub fn f(){ 1.0 } }\nmod b { use a::f }\nmod c { use a::* }\nuse b::f\nuse c::f\n",
        );
        assert_eq!(
            errs,
            [
                "Member \"f\" is not found in module \"b\"",
                "Member \"f\" is not found in module \"c\""
            ]
        );
    }

    #[test]
    fn relative_wildcard_reexport_is_found() {
        let errs = resolve_errors(
            "mod a {\nmod inner { pub fn f(){ 1.0 } }\npub use inner::*\n}\nuse a::f\nuse a::missing\n",
        );
        assert_eq!(errs, ["Member \"missing\" is not found in module \"a\""]);
    }

    #[test]
    fn cyclic_wildcard_reexport_terminates() {
        let errs =
            resolve_errors("mod a { pub fn f(){ 1.0 }\npub use a::* }\nuse a::f\nuse a::missing\n");
        assert_eq!(errs, ["Member \"missing\" is not found in module \"a\""]);
    }

    #[test]
    fn module_failed_to_load_is_reported_only_once() {
        let errs = resolve_errors("use no_such_module_file::{a, b}\n");
        assert_eq!(errs.len(), 1, "{errs:?}");
        assert!(errs[0].contains("not found"), "{errs:?}");
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod test {
    use super::*;
    use crate::compiler::parser::parse_program;
    use crate::test_utils::create_test_tmp_dir;
    use std::fs;

    /// Load two modules that refer to their own `conflict_util.mmm`, and return the errors.
    fn load_two_modules(test_name: &str, import: &str, second_util: &str) -> Vec<String> {
        let root = create_test_tmp_dir(test_name);
        let write = |path: &str, content: &str| {
            let path = root.join(path);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, content).unwrap();
        };
        write("a/conflict_util.mmm", "pub fn value(){ 1.0 }\n");
        write("b/conflict_util.mmm", second_util);
        write("a/conflict_a.mmm", import);
        write("b/conflict_b.mmm", import);
        let main = "include(\"./a/conflict_a.mmm\")\ninclude(\"./b/conflict_b.mmm\")\n";
        write("main.mmm", main);

        let main_path = root.join("main.mmm");
        let (program, parse_errors) = parse_program(main, main_path.clone());
        assert!(parse_errors.is_empty());
        let (_, _, errors) = expr_from_program(program, main_path);
        fs::remove_dir_all(root).unwrap();
        errors.iter().map(|e| e.get_message()).collect()
    }

    #[test]
    fn use_of_different_files_with_one_name_is_an_error() {
        let errors = load_two_modules(
            "module_conflict",
            "use conflict_util::value\n",
            "pub fn value(){ 20.0 }\n",
        );
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].contains("used by two different files"));
    }

    #[test]
    fn use_of_identical_copies_is_accepted() {
        let errors = load_two_modules(
            "module_identical_copies",
            "use conflict_util::value\n",
            "pub fn value(){ 1.0 }\n",
        );
        assert!(errors.is_empty(), "{errors:?}");
    }
}
