use crate::symbols::{BindingKind, SymbolId, SymbolTable};
use ndc_core::collections::{HashMap, HashSet};
use ndc_core::{Intrinsic, NodeId};
use ndc_lexer::Span;
use ndc_parser::{
    AssignmentTarget, AssignmentTargetLocation, BindingPattern, BindingPatternLocation, Expression,
    ExpressionLocation, ForBody, ForIteration, StructField, TypeExpr, TypeParameter,
};
use std::rc::Rc;

/// A scope in the resolver's scope tree.
#[derive(Debug, Eq, PartialEq, Copy, Clone, Hash)]
pub struct ScopeId(usize);

/// A lexical scope: what it binds, in order, and where it sits in the tree.
#[derive(Debug)]
pub struct Scope {
    parent: Option<ScopeId>,
    /// How many values the parent had bound when this scope was entered. In
    /// `let a = 1; { let b = 2; } let c = 3;`, the block was entered after 1.
    entered_after: usize,
    bindings: Vec<SymbolId>,
    /// The `bindings` of each name, oldest first, once the scope binds
    /// [`INDEXED_FROM`] values: looking a name up then doesn't take longer
    /// the more the scope binds, while a small scope is looked through.
    by_name: Option<HashMap<Rc<str>, Vec<SymbolId>>>,
    types: Vec<SymbolId>,
    kind: ScopeKind,
}

/// How many values a scope binds before it indexes them by name.
const INDEXED_FROM: usize = 16;

#[derive(Debug)]
pub(crate) struct ScopeTree {
    current: ScopeId,
    scopes: Vec<Scope>,
    /// The scope that binds each value, and its position among that scope's bindings.
    bound_in: HashMap<SymbolId, (ScopeId, usize)>,
    /// The parameter scope of each function, keyed by its declaration node.
    function_scopes: HashMap<NodeId, ScopeId>,
}

#[derive(Debug)]
pub struct NameResolver {
    symbols: SymbolTable,
    scopes: ScopeTree,
    /// The symbol each binding pattern identifier or named function
    /// introduces. In `let (a, b) = ...`, keyed by the `a` and `b` pattern
    /// nodes. In `fn a(x) { }`, keyed by the function declaration's node,
    /// since the name has no node of its own.
    declarations: HashMap<NodeId, SymbolId>,
    /// Where each variable is declared: the name in its `let`, parameter
    /// list or loop head. In `let (a, b) = ...`, `a` and `b`.
    declared_at: HashMap<SymbolId, Span>,
    /// Every symbol an identifier use could mean, keyed by the identifier's
    /// node. The type pass picks between them.
    references: HashMap<NodeId, Candidates>,
    /// The symbol each identifier assignment target writes to, keyed by the
    /// target's node. In `x = 1`, the `x` node.
    assignments: HashMap<NodeId, SymbolId>,
    /// The outer symbols each function captures, keyed by its declaration node, in order of first use.
    /// In `fn outer() { let x = 1; fn inner() { x } }`, `inner` captures `[x]`.
    captures: HashMap<NodeId, Vec<SymbolId>>,
    /// Symbols some closure captures. They must outlive their scope (see #227).
    captured: HashSet<SymbolId>,
    /// The operations each augmented assignment can use, keyed by its node.
    /// In `x += 1`, the candidates for `+=` and `+`.
    augmented: HashMap<NodeId, AugmentedCandidates>,
    /// Getter candidates for reads through an accessor, keyed by the reading node.
    /// For `p.x`, the member access node's `x`. For `xs[i] += 1`, the target node's `[]`.
    /// Member targets always get one, as their type is what the getter returns:
    /// for `p.x = 1`, the target node's `x`.
    getters: HashMap<NodeId, Candidates>,
    /// Setter candidates for writes through an accessor, keyed by the target node.
    /// In `p.x = 1`, `x=`. In `xs[i] = 1`, `[]=`.
    setters: HashMap<NodeId, Candidates>,
    /// The function each recorded use sits in, keyed like the tables above:
    /// the reference, assignment target, accessor use or augmented assignment.
    /// Absent at the program's top level. In `fn f() { x }`, the `x` node maps
    /// to `f`'s declaration.
    use_sites: HashMap<NodeId, NodeId>,
    /// The type each name in an annotation refers to, keyed by the name's node.
    /// In `let m: %{String: P}`, the `Map`, `String` and `P` nodes.
    type_names: HashMap<NodeId, SymbolId>,
    /// What each struct declaration binds, keyed by the declaration's node.
    structs: HashMap<NodeId, StructSymbols>,
    /// The type each type parameter a function declares binds, keyed by the
    /// type parameter's node. In `fn f<T>(x: T)`, the `T` node.
    type_parameters: HashMap<NodeId, SymbolId>,
    /// Each native's position in the function registry, which is also its
    /// global slot in the VM. With `new(["len", "+"])`, `len` is 0 and `+` is 1.
    native_slots: HashMap<SymbolId, usize>,
    /// The symbols of the built-in types, in the order their names were
    /// given: with `new([], ["Int", "Option"])`, `Int`'s and then `Option`'s.
    builtin_types: Vec<SymbolId>,
    /// The natives the compiler writes as bytecode where they're used, as
    /// `cast`. Each still has its registry position in [`Self::native_slots`].
    intrinsics: HashMap<SymbolId, Intrinsic>,
    /// Every error found, from names nothing declares, which resolution
    /// carries on past, and from statements that failed to resolve, where
    /// it carries on with the next statement.
    errors: Vec<NameResolutionError>,
    /// How many statements have failed to resolve.
    failed_statements: usize,
}

#[derive(Debug, Clone, thiserror::Error)]
pub enum NameResolutionError {
    #[error("Identifier {name} has not previously been declared")]
    UnknownName {
        name: String,
        /// A visible name that is spelled almost the same, for a likely typo:
        /// `total` for `totl`.
        suggestion: Option<String>,
        span: Span,
    },
    #[error("Illegal redefinition of parameter {name}")]
    DuplicateParameter { name: String, span: Span },
    #[error("Illegal redefinition of variable {name} as a function in the same scope")]
    IllegalFunctionRedefinition { name: String, span: Span },
    #[error("This lvalue is required to be a single identifier")]
    SequenceTargetNotAllowed { span: Span },
    #[error("unknown type `{name}`")]
    UnknownType { name: String, span: Span },
    #[error("Struct '{name}' is not allowed to shadow the built-in type '{name}'")]
    StructShadowsBuiltinType { name: String, span: Span },
    #[error("Illegal redefinition of struct '{name}'")]
    StructRedefinition { name: String, span: Span },
    #[error("Illegal redefinition of field '{field}' in struct '{struct_name}'")]
    DuplicateField {
        field: String,
        struct_name: String,
        span: Span,
    },
    #[error("Illegal redefinition of variable {name} as a struct in the same scope")]
    IllegalStructRedefinition { name: String, span: Span },
    #[error("Can't assign to the built-in function '{name}'")]
    AssignToBuiltin { name: String, span: Span },
    #[error("No function named '{name}'")]
    VariableIsNotAFunction { name: String, span: Span },
    #[error("Can't assign to the function '{name}'")]
    AssignToFunction { name: String, span: Span },
    #[error("Illegal redefinition of type parameter {name}")]
    DuplicateTypeParameter { name: String, span: Span },
    #[error("Type parameter '{name}' is not allowed to shadow the built-in type '{name}'")]
    TypeParameterShadowsBuiltinType { name: String, span: Span },
}

impl NameResolutionError {
    /// Advice on how to fix the error, when there is any.
    pub fn help_text(&self) -> Option<String> {
        match self {
            Self::AssignToFunction { name, .. } => Some(format!(
                "A function declared with `fn` can't be replaced. \
                 To have a variable that holds a function, declare it with `let {name} = fn(...) {{ ... }}`"
            )),
            Self::UnknownType { name, .. } if name == "List" => {
                Some("A list type is written `[T]`, as in `[Int]`".to_string())
            }
            Self::UnknownType { name, .. } if name == "Tuple" => {
                Some("A tuple type is written `(A, B)`, as in `(Int, String)`".to_string())
            }
            Self::UnknownType { name, .. } if name == "Map" => Some(
                "A map type is written `%{K: V}`, as in `%{String: Int}`, and a set type `%{K}`"
                    .to_string(),
            ),
            Self::UnknownName {
                suggestion: Some(suggestion),
                ..
            } => Some(format!("Did you mean `{suggestion}`?")),
            Self::VariableIsNotAFunction { name, .. } => Some(format!(
                "'{name}' is a variable, and `x.{name}` only finds functions. Call it as `{name}(x)` instead"
            )),
            _ => None,
        }
    }

    pub fn span(&self) -> Span {
        match self {
            Self::UnknownName { span, .. }
            | Self::DuplicateParameter { span, .. }
            | Self::IllegalFunctionRedefinition { span, .. }
            | Self::SequenceTargetNotAllowed { span }
            | Self::UnknownType { span, .. }
            | Self::StructShadowsBuiltinType { span, .. }
            | Self::StructRedefinition { span, .. }
            | Self::DuplicateField { span, .. }
            | Self::IllegalStructRedefinition { span, .. }
            | Self::AssignToBuiltin { span, .. }
            | Self::VariableIsNotAFunction { span, .. }
            | Self::AssignToFunction { span, .. }
            | Self::DuplicateTypeParameter { span, .. }
            | Self::TypeParameterShadowsBuiltinType { span, .. } => *span,
        }
    }
}

/// Same-named symbols visible at a use, nearest scope first, newest first
/// within a scope. For `x` in `let x = 1; { let x = 2; x }`: `[[x2], [x1]]`.
/// A name nothing declares has none, and so may an augmented operator.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Candidates(Vec<Vec<SymbolId>>);

/// The two operations an augmented assignment can use. For `xs ++= ys`:
/// `in_place` holds `++=` (mutates `xs`), `operator` holds `++` (builds a new value
/// that is written back). Either may be empty; the type pass picks.
#[derive(Debug, Clone)]
pub struct AugmentedCandidates {
    pub in_place: Candidates,
    pub operator: Candidates,
}

/// The symbols a struct declaration binds. For `struct Point { x: Int }`: the
/// type `Point`, the constructor `Point`, and the getter `x` with the setter `x=`.
#[derive(Debug, Clone)]
pub struct StructSymbols {
    /// `Point` in annotations such as `let p: Point`.
    pub type_symbol: SymbolId,
    /// `Point` in calls such as `Point(1)`.
    pub constructor: SymbolId,
    /// The getter and setter of each field, in declaration order.
    pub accessors: Vec<(SymbolId, SymbolId)>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ScopeKind {
    /// Natives such as `len` and `+`. The VM keeps them as globals, so they're never captured.
    Builtins,
    /// The program's top level. In `let x = 1; fn f() { x }`, `x` lives here and `f` captures it.
    Program,
    /// The parameters of the function declared at this node, named or lambda.
    Function(NodeId),
    /// `{ … }` bodies and `for` iterations. Not a function boundary.
    Block,
}

impl Scope {
    pub(crate) fn new(kind: ScopeKind, parent: Option<ScopeId>, entered_after: usize) -> Self {
        Self {
            parent,
            entered_after,
            bindings: Vec::default(),
            by_name: None,
            types: Vec::default(),
            kind,
        }
    }

    pub fn kind(&self) -> ScopeKind {
        self.kind
    }

    /// The enclosing scope, or `None` for the builtins scope at the root.
    pub fn parent(&self) -> Option<ScopeId> {
        self.parent
    }

    /// The values this scope binds, in the order they were declared.
    pub fn bindings(&self) -> &[SymbolId] {
        &self.bindings
    }

    /// How many values the parent had bound when this scope was entered. In
    /// `let a = 1; { let b = 2; } let c = 3;`, the block was entered after 1.
    pub fn entered_after(&self) -> usize {
        self.entered_after
    }

    pub(crate) fn bind(&mut self, symbol_id: SymbolId, table: &SymbolTable) {
        self.bindings.push(symbol_id);
        if let Some(by_name) = &mut self.by_name {
            by_name
                .entry(table.shared_name(symbol_id))
                .or_default()
                .push(symbol_id);
        } else if self.bindings.len() >= INDEXED_FROM {
            let mut by_name = HashMap::<Rc<str>, Vec<SymbolId>>::default();
            for &symbol in &self.bindings {
                by_name
                    .entry(table.shared_name(symbol))
                    .or_default()
                    .push(symbol);
            }
            self.by_name = Some(by_name);
        }
    }

    pub(crate) fn bind_type(&mut self, symbol_id: SymbolId) {
        self.types.push(symbol_id);
    }

    pub(crate) fn lookup(&self, name: &str, table: &SymbolTable) -> Option<SymbolId> {
        match &self.by_name {
            Some(by_name) => by_name
                .get(name)
                .and_then(|symbols| symbols.last().copied()),
            None => Self::newest(&self.bindings, name, table),
        }
    }

    pub(crate) fn lookup_type(&self, name: &str, table: &SymbolTable) -> Option<SymbolId> {
        Self::newest(&self.types, name, table)
    }

    fn newest(symbols: &[SymbolId], name: &str, table: &SymbolTable) -> Option<SymbolId> {
        symbols
            .iter()
            .rev()
            .copied()
            .find(|&id| table.name(id) == name)
    }

    fn candidates(&self, name: &str, table: &SymbolTable) -> Vec<SymbolId> {
        match &self.by_name {
            Some(by_name) => by_name
                .get(name)
                .map_or_else(Vec::new, |symbols| symbols.iter().rev().copied().collect()),
            None => self
                .bindings
                .iter()
                .rev()
                .filter(|id| table.name(**id) == name)
                .copied()
                .collect(),
        }
    }
}

impl ScopeTree {
    pub(crate) fn new() -> Self {
        Self {
            current: ScopeId(0),
            scopes: vec![Scope::new(ScopeKind::Builtins, None, 0)],
            bound_in: Default::default(),
            function_scopes: Default::default(),
        }
    }

    pub(crate) fn bind(&mut self, symbol_id: SymbolId, table: &SymbolTable) {
        self.bind_in(self.current, symbol_id, table);
    }

    /// Binds a value in `scope`, which may not be the current one.
    fn bind_in(&mut self, scope: ScopeId, symbol_id: SymbolId, table: &SymbolTable) {
        let position = self.scopes[scope.0].bindings.len();
        self.scopes[scope.0].bind(symbol_id, table);
        self.bound_in.insert(symbol_id, (scope, position));
    }

    /// The program's top-level scope.
    fn program(&self) -> ScopeId {
        let position = self
            .scopes
            .iter()
            .position(|scope| scope.kind == ScopeKind::Program)
            .expect("internal error: the resolver starts in the program scope");
        ScopeId(position)
    }

    /// Binds a type name in the current scope. Types aren't runtime values, so
    /// they're never captured and need no `bound_in` entry.
    pub(crate) fn bind_type(&mut self, symbol_id: SymbolId) {
        self.scopes[self.current.0].bind_type(symbol_id);
    }

    /// The value symbols bound in the current scope, oldest first.
    pub(crate) fn current_bindings(&self) -> &[SymbolId] {
        &self.scopes[self.current.0].bindings
    }

    /// The innermost function declaration the current scope is in, if any.
    pub(crate) fn current_function(&self) -> Option<NodeId> {
        self.chain().find_map(|scope| match scope.kind {
            ScopeKind::Function(node) => Some(node),
            _ => None,
        })
    }

    /// The current scope followed by its ancestors, ending at the root.
    fn chain(&self) -> impl Iterator<Item = &Scope> {
        self.ancestors(self.current).map(|id| &self.scopes[id.0])
    }

    /// `from` and its ancestors, ending at the root.
    fn ancestors(&self, from: ScopeId) -> impl Iterator<Item = ScopeId> {
        std::iter::successors(Some(from), |id| self.scopes[id.0].parent)
    }

    /// Functions a use of `symbol` from the current scope reaches through, innermost
    /// first. In `fn f() { let y = 1; fn g() { y } }`, a use of `y` in `g` crosses `[g]`.
    /// Natives are globals, so uses of them cross nothing.
    pub(crate) fn crossed_functions(&self, symbol: SymbolId) -> Vec<NodeId> {
        let (bound_in, _) = self.bound_in[&symbol];

        if self.scopes[bound_in.0].kind == ScopeKind::Builtins {
            return Vec::new();
        }

        self.ancestors(self.current)
            .take_while(|&id| id != bound_in)
            .filter_map(|id| match self.scopes[id.0].kind {
                ScopeKind::Function(node) => Some(node),
                _ => None,
            })
            .collect()
    }

    pub(crate) fn lookup(&self, name: &str, table: &SymbolTable) -> Option<SymbolId> {
        self.chain().find_map(|scope| scope.lookup(name, table))
    }

    /// The type named `name` in the current scope only, ignoring enclosing scopes.
    pub(crate) fn current_type(&self, name: &str, table: &SymbolTable) -> Option<SymbolId> {
        self.scopes[self.current.0].lookup_type(name, table)
    }

    /// The built-in type named `name`, if there is one.
    pub(crate) fn builtin_type(&self, name: &str, table: &SymbolTable) -> Option<SymbolId> {
        self.scopes[0].lookup_type(name, table)
    }

    /// The innermost type named `name`. Types never overload, so there's at most one.
    pub(crate) fn lookup_type(&self, name: &str, table: &SymbolTable) -> Option<SymbolId> {
        self.chain()
            .find_map(|scope| scope.lookup_type(name, table))
    }

    pub(crate) fn enter_scope(&mut self, kind: ScopeKind) {
        let entered_after = self.scopes[self.current.0].bindings.len();
        self.scopes
            .push(Scope::new(kind, Some(self.current), entered_after));
        self.current = ScopeId(self.scopes.len() - 1);
        if let ScopeKind::Function(node) = kind {
            self.function_scopes.insert(node, self.current);
        }
    }

    pub(crate) fn leave_scope(&mut self) {
        self.current = self.scopes[self.current.0]
            .parent
            .expect("internal error: scope stack is empty");
    }

    pub(crate) fn candidates(&self, name: &str, table: &SymbolTable) -> Candidates {
        Candidates(
            self.chain()
                .map(|scope| scope.candidates(name, table))
                .filter(|group| !group.is_empty())
                .collect(),
        )
    }

    /// The name visible from the current scope that is closest to `name`, if
    /// it's close enough to be a typo of it: `total` for `totl` or `ttoal`.
    /// Only symbols `accept` takes count, and only names that are identifiers,
    /// so operators are never suggested. The nearest scope wins a tie.
    pub(crate) fn similar_name(
        &self,
        name: &str,
        table: &SymbolTable,
        accept: impl Fn(BindingKind) -> bool,
    ) -> Option<String> {
        let allowed = match name.chars().count() {
            0..=2 => return None,
            3..=5 => 1,
            6..=8 => 2,
            _ => 3,
        };
        let is_identifier = |candidate: &str| {
            candidate
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '?')
        };
        let mut best: Option<(usize, &str)> = None;
        for scope in self.chain() {
            for &symbol in scope.bindings.iter().rev() {
                let candidate = table.name(symbol);
                if candidate == name || !accept(table.kind(symbol)) || !is_identifier(candidate) {
                    continue;
                }
                let distance = strsim::damerau_levenshtein(name, candidate).min(
                    strsim::damerau_levenshtein(&name.to_lowercase(), &candidate.to_lowercase()),
                );
                if distance <= allowed && best.is_none_or(|(closest, _)| distance < closest) {
                    best = Some((distance, candidate));
                }
            }
        }
        best.map(|(_, candidate)| candidate.to_string())
    }

    /// Same-named symbols in the current scope only, newest first. Empty when
    /// the name is unbound here, even if an enclosing scope binds it.
    pub(crate) fn current_candidates(&self, name: &str, table: &SymbolTable) -> Vec<SymbolId> {
        self.scopes[self.current.0].candidates(name, table)
    }
}

impl NameResolver {
    /// Creates a new name resolver with the supplied `builtins` and `builtin_types` declared
    /// in a scope outside the program. With `new([("len", None)], ["Int"])`, a top-level
    /// `let len = 99` shadows the native instead of sharing its scope, so a later `len`
    /// resolves to `[[let len], [native len]]`, and `x: Int` names the built-in type.
    /// A builtin given an [`Intrinsic`] is one the compiler writes as bytecode.
    pub fn new<'a, 'b>(
        builtins: impl IntoIterator<Item = (&'a str, Option<Intrinsic>)>,
        builtin_types: impl IntoIterator<Item = &'b str>,
    ) -> Self {
        let mut scopes = ScopeTree::new();
        let mut symbols = SymbolTable::default();

        let mut native_slots = HashMap::default();
        let mut intrinsics = HashMap::default();
        for (slot, (builtin, intrinsic)) in builtins.into_iter().enumerate() {
            let symbol = symbols.declare(builtin.to_string(), BindingKind::Function);
            scopes.bind(symbol, &symbols);
            native_slots.insert(symbol, slot);
            if let Some(intrinsic) = intrinsic {
                intrinsics.insert(symbol, intrinsic);
            }
        }
        let builtin_types = builtin_types
            .into_iter()
            .map(|name| {
                let symbol = symbols.declare(name.to_string(), BindingKind::Type);
                scopes.bind_type(symbol);
                symbol
            })
            .collect();

        scopes.enter_scope(ScopeKind::Program);
        Self {
            symbols,
            scopes,
            declarations: Default::default(),
            declared_at: Default::default(),
            references: Default::default(),
            assignments: Default::default(),
            captures: Default::default(),
            captured: Default::default(),
            augmented: Default::default(),
            use_sites: Default::default(),
            getters: Default::default(),
            setters: Default::default(),
            type_names: Default::default(),
            structs: Default::default(),
            type_parameters: Default::default(),
            native_slots,
            builtin_types,
            intrinsics,
            errors: Default::default(),
            failed_statements: 0,
        }
    }

    /// Records a use of `symbol` from the current scope. Every function the use
    /// reaches through captures it. In `fn outer() { let x = 1; fn inner() { x } }`,
    /// the use of `x` adds `x` to `inner`'s captures.
    fn record_use(&mut self, symbol: SymbolId) {
        let crossed = self.scopes.crossed_functions(symbol);
        if crossed.is_empty() {
            return;
        }

        for node in crossed {
            let captures = self.captures.entry(node).or_default();
            if !captures.contains(&symbol) {
                captures.push(symbol);
            }
        }

        self.captured.insert(symbol);
    }

    /// Records that the use keyed by `node` sits in the current function, so
    /// the layout knows which frame it is reached from.
    fn record_use_site(&mut self, node: NodeId) {
        if let Some(function) = self.scopes.current_function() {
            self.use_sites.insert(node, function);
        }
    }

    /// Resolves `statement`, recording its errors instead of returning them so
    /// the statements after it still resolve, and returns whether it resolved:
    /// it and every statement in it. A name nothing declares is an error that
    /// doesn't stop it, and resolves to no symbol, as `missing` in `let x =
    /// missing; x + 1`. Any other error stops the statement it's in.
    pub fn resolve_statement(&mut self, statement: &ExpressionLocation) -> bool {
        let failed_before = self.failed_statements;
        if let Err(error) = self.resolve(statement) {
            self.errors.push(error);
            self.failed_statements += 1;
        }
        self.failed_statements == failed_before
    }

    /// The value symbols bound in the current scope, oldest first. A failed
    /// statement keeps what it bound before its error: `fn f() => missing`
    /// still binds `f`.
    pub fn current_bindings(&self) -> &[SymbolId] {
        self.scopes.current_bindings()
    }

    /// The native symbols in registry order: the first is the native in slot 0.
    pub fn native_symbols(&self) -> Vec<SymbolId> {
        let mut natives = self.native_slots.iter().collect::<Vec<_>>();
        natives.sort_by_key(|&(_, &slot)| slot);
        natives.into_iter().map(|(&symbol, _)| symbol).collect()
    }

    /// The symbols of the built-in types, in the order their names were
    /// given.
    pub fn builtin_type_symbols(&self) -> &[SymbolId] {
        &self.builtin_types
    }

    /// Declares a top-level value named `name` that no code refers to by
    /// name, as no identifier can be spelled like it: an instance of a generic
    /// function, which the analyser picks for the calls that use it. Being
    /// top-level, it's a global.
    pub fn declare_instance(&mut self, name: String) -> SymbolId {
        let symbol = self.symbols.declare(name, BindingKind::Function);
        let program = self.scopes.program();
        self.scopes.bind_in(program, symbol, &self.symbols);
        symbol
    }

    /// The symbol a resolved declaration introduced: a binding pattern identifier's
    /// or a named function's, keyed by its node.
    pub fn declared_symbol(&self, node: NodeId) -> SymbolId {
        self.declarations[&node]
    }

    /// The innermost symbol the identifier at `node` could mean.
    pub fn innermost_reference(&self, node: NodeId) -> SymbolId {
        self.references[&node].innermost()
    }

    /// Every symbol the identifier at `node` could mean: none if nothing
    /// declares it.
    pub fn reference_candidates(&self, node: NodeId) -> &Candidates {
        &self.references[&node]
    }

    /// The getters a read through the accessor at `node` could use. `None`
    /// where nothing reads through a getter, like the target of `xs[i] = 1`.
    pub fn getter_candidates(&self, node: NodeId) -> Option<&Candidates> {
        self.getters.get(&node)
    }

    /// The setters a write through the assignment target at `node` could use.
    pub fn setter_candidates(&self, node: NodeId) -> &Candidates {
        &self.setters[&node]
    }

    /// The operations the augmented assignment at `node` could use.
    pub fn augmented_candidates(&self, node: NodeId) -> &AugmentedCandidates {
        &self.augmented[&node]
    }

    /// The function declaration the use keyed by `node` sits in: a reference,
    /// an assignment target, an accessor use or an augmented assignment.
    /// `None` at the program's top level.
    pub fn use_site(&self, node: NodeId) -> Option<NodeId> {
        self.use_sites.get(&node).copied()
    }

    /// How many scopes the resolver has created, the builtins and program
    /// scopes included. Scopes are only ever added, so the ones a batch
    /// creates are those after the count before it.
    pub fn scope_count(&self) -> usize {
        self.scopes.scopes.len()
    }

    /// The outer symbols the function declared at `node` captures, in order of first use.
    pub fn captures_of(&self, node: NodeId) -> &[SymbolId] {
        self.captures.get(&node).map_or(&[], Vec::as_slice)
    }

    /// Every scope, in the order they were entered, starting with the builtins.
    pub fn scopes(&self) -> impl Iterator<Item = (ScopeId, &Scope)> {
        self.scopes
            .scopes
            .iter()
            .enumerate()
            .map(|(index, scope)| (ScopeId(index), scope))
    }

    pub fn scope(&self, id: ScopeId) -> &Scope {
        &self.scopes.scopes[id.0]
    }

    /// The scope that binds the value `symbol`.
    pub fn scope_of(&self, symbol: SymbolId) -> ScopeId {
        self.scopes.bound_in[&symbol].0
    }

    /// Where `symbol` comes among its scope's bindings: in `let a = 1; let b = 2;`,
    /// `a` is 0 and `b` is 1.
    pub fn binding_position(&self, symbol: SymbolId) -> usize {
        self.scopes.bound_in[&symbol].1
    }

    /// Whether some closure captures `symbol`, so it must outlive its scope.
    pub fn is_captured(&self, symbol: SymbolId) -> bool {
        self.captured.contains(&symbol)
    }

    /// The native's position in the function registry, which is also its global
    /// slot in the VM. `None` for anything that isn't a native.
    pub fn native_slot(&self, symbol: SymbolId) -> Option<usize> {
        self.native_slots.get(&symbol).copied()
    }

    /// What the compiler writes in place of a use of `symbol`, if it's an
    /// intrinsic.
    pub fn intrinsic(&self, symbol: SymbolId) -> Option<Intrinsic> {
        self.intrinsics.get(&symbol).copied()
    }

    /// How many natives the resolver was created with.
    pub fn native_count(&self) -> usize {
        self.native_slots.len()
    }

    /// The parameter scope of the function declared at `function`.
    pub fn function_scope(&self, function: NodeId) -> ScopeId {
        self.scopes.function_scopes[&function]
    }

    /// The type the type parameter declared at `node` binds.
    pub fn type_parameter_symbol(&self, node: NodeId) -> SymbolId {
        self.type_parameters[&node]
    }

    /// The type symbol the name in an annotation at `node` refers to.
    pub fn type_name_symbol(&self, node: NodeId) -> SymbolId {
        self.type_names[&node]
    }

    /// The symbol the identifier assignment target at `node` writes to.
    pub fn assigned_symbol(&self, node: NodeId) -> SymbolId {
        self.assignments[&node]
    }

    /// Every symbol the resolver declared, with its name and kind.
    pub fn symbols(&self) -> &SymbolTable {
        &self.symbols
    }

    pub fn symbol_name(&self, symbol: SymbolId) -> &str {
        self.symbols.name(symbol)
    }

    /// Where the variable `symbol` is declared, if it's a variable: the name
    /// in its `let`, parameter list or loop head.
    pub fn declared_at(&self, symbol: SymbolId) -> Option<Span> {
        self.declared_at.get(&symbol).copied()
    }

    /// What the struct declared at `node` bound.
    pub fn struct_symbols(&self, node: NodeId) -> &StructSymbols {
        &self.structs[&node]
    }

    /// The symbol each binding pattern identifier or named function
    /// declares, by its node, as [`Self::declared_symbol`] has them.
    pub fn declarations(&self) -> impl Iterator<Item = (NodeId, SymbolId)> + '_ {
        self.declarations
            .iter()
            .map(|(&node, &symbol)| (node, symbol))
    }

    /// Every symbol each identifier use could mean, by the identifier's
    /// node, as [`Self::reference_candidates`] has them.
    pub fn references(&self) -> impl Iterator<Item = (NodeId, &Candidates)> + '_ {
        self.references
            .iter()
            .map(|(&node, candidates)| (node, candidates))
    }

    /// The symbol each identifier assignment target writes to, by the
    /// target's node, as [`Self::assigned_symbol`] has them.
    pub fn assignments(&self) -> impl Iterator<Item = (NodeId, SymbolId)> + '_ {
        self.assignments
            .iter()
            .map(|(&node, &symbol)| (node, symbol))
    }

    /// The type each name in an annotation refers to, by the name's node, as
    /// [`Self::type_name_symbol`] has them.
    pub fn type_names(&self) -> impl Iterator<Item = (NodeId, SymbolId)> + '_ {
        self.type_names
            .iter()
            .map(|(&node, &symbol)| (node, symbol))
    }

    /// What each struct declaration binds, by its node, as
    /// [`Self::struct_symbols`] has them.
    pub fn structs(&self) -> impl Iterator<Item = (NodeId, &StructSymbols)> + '_ {
        self.structs.iter().map(|(&node, symbols)| (node, symbols))
    }

    /// The type each type parameter declares, by its node, as
    /// [`Self::type_parameter_symbol`] has them.
    pub fn type_parameters(&self) -> impl Iterator<Item = (NodeId, SymbolId)> + '_ {
        self.type_parameters
            .iter()
            .map(|(&node, &symbol)| (node, symbol))
    }

    /// The errors recorded so far, leaving none behind.
    pub fn take_errors(&mut self) -> Vec<NameResolutionError> {
        std::mem::take(&mut self.errors)
    }

    /// Resolve lexical names: values, accessors, and the type names in annotations.
    /// Choosing overloads, checking types and validating control flow belong to
    /// later passes.
    fn resolve(&mut self, loc: &ExpressionLocation) -> Result<(), NameResolutionError> {
        match &loc.expression {
            Expression::BoolLiteral(_)
            | Expression::NoneLiteral
            | Expression::StringLiteral(_)
            | Expression::NumericLiteral(_)
            | Expression::Break
            | Expression::Continue => {}
            Expression::Identifier {
                name,
                type_arguments,
                ..
            } => {
                for argument in type_arguments {
                    self.resolve_type(argument)?;
                }
                let candidates = self.use_written_name(name, loc.span);
                self.references.insert(loc.id, candidates);
                self.record_use_site(loc.id);
            }
            Expression::Statement(inner)
            | Expression::Grouping(inner)
            | Expression::Return { value: inner } => self.resolve(inner)?,
            Expression::Logical { left, right, .. } => {
                self.resolve(left)?;
                self.resolve(right)?;
            }
            Expression::VariableDeclaration {
                l_value,
                annotated_type,
                value,
            } => {
                let resolved = match annotated_type {
                    Some(annotation) => self.resolve_type(annotation),
                    None => Ok(()),
                }
                .and_then(|()| self.resolve(value));
                // The names are declared even when the annotation or value
                // fails, so that later uses of them report nothing further.
                self.declare_pattern(l_value);
                resolved?;
            }
            Expression::Assignment { l_value, r_value } => {
                self.resolve_target(l_value)?;
                self.resolve(r_value)?;
            }
            Expression::Block { statements } => {
                self.in_scope(ScopeKind::Block, |resolver| {
                    for statement in statements {
                        resolver.resolve_statement(statement);
                    }
                    Ok(())
                })?;
            }
            Expression::If {
                condition,
                on_true,
                on_false,
            } => {
                self.resolve(condition)?;
                self.resolve(on_true)?;
                if let Some(on_false) = on_false {
                    self.resolve(on_false)?;
                }
            }
            Expression::While {
                expression,
                loop_body,
            } => {
                self.resolve(expression)?;
                self.resolve(loop_body)?;
            }
            Expression::For { iterations, body } => {
                // A map comprehension's default is evaluated once, before the
                // loop starts, so it can't see the loop's binders.
                if let ForBody::Map {
                    default: Some(default),
                    ..
                } = body.as_ref()
                {
                    self.resolve(default)?;
                }
                self.resolve_for(iterations, body)?;
            }
            Expression::Call {
                function,
                arguments,
            }
            | Expression::OperatorCall {
                function,
                arguments,
            } => {
                self.resolve(function)?;
                for argument in arguments {
                    self.resolve(argument)?;
                }
            }
            Expression::MethodCall {
                function,
                arguments,
            } => {
                let Expression::Identifier {
                    name,
                    type_arguments,
                    ..
                } = &function.expression
                else {
                    unreachable!("the parser only builds method calls with a named callee");
                };
                for argument in type_arguments {
                    self.resolve_type(argument)?;
                }
                let candidates = self.use_written_function_name(name, function.span);
                self.references.insert(function.id, candidates);
                self.record_use_site(function.id);
                for argument in arguments {
                    self.resolve(argument)?;
                }
            }
            Expression::MemberAccess {
                receiver,
                member,
                member_span,
                ..
            } => {
                self.resolve(receiver)?;
                let candidates = self.use_written_function_name(member, *member_span);
                self.getters.insert(loc.id, candidates);
                self.record_use_site(loc.id);
            }
            Expression::Tuple { values } | Expression::List { values } => {
                for value in values {
                    self.resolve(value)?;
                }
            }
            Expression::Map { values, default } => {
                for (key, value) in values {
                    self.resolve(key)?;
                    if let Some(value) = value {
                        self.resolve(value)?;
                    }
                }
                if let Some(default) = default {
                    self.resolve(default)?;
                }
            }
            Expression::RangeInclusive { start, end }
            | Expression::RangeExclusive { start, end } => {
                if let Some(start) = start {
                    self.resolve(start)?;
                }
                if let Some(end) = end {
                    self.resolve(end)?;
                }
            }
            Expression::FunctionDeclaration {
                name,
                type_parameters,
                parameters,
                body,
                return_annotation,
                ..
            } => {
                if let Some(name) = name {
                    if self.has_plain_binding_here(name) {
                        return Err(NameResolutionError::IllegalFunctionRedefinition {
                            name: name.clone(),
                            span: loc.span,
                        });
                    }
                    let symbol = self.declare_function(name.clone());
                    self.declarations.insert(loc.id, symbol);
                }

                // Parameter lists are short, so a linear scan beats hashing.
                let mut names = Vec::new();
                self.in_scope(ScopeKind::Function(loc.id), |resolver| {
                    resolver.declare_type_parameters(type_parameters)?;
                    for parameter in parameters {
                        let param_name = parameter.name();
                        if names.contains(&param_name) {
                            return Err(NameResolutionError::DuplicateParameter {
                                name: param_name.to_string(),
                                span: parameter.span,
                            });
                        }
                        names.push(param_name);
                        // Besides the type parameters, only struct declarations add
                        // types, and none can appear among the parameters.
                        if let Some(annotation) = &parameter.annotation {
                            resolver.resolve_type(annotation)?;
                        }
                        resolver.declare_pattern(&parameter.lvalue);
                    }
                    if let Some(annotation) = return_annotation {
                        resolver.resolve_type(annotation)?;
                    }

                    resolver.resolve(body)
                })?;
            }
            Expression::StructDeclaration { name, fields, .. } => {
                let symbols = self.declare_struct(name, fields, loc.span)?;
                self.structs.insert(loc.id, symbols);
            }
            Expression::OpAssignment {
                l_value,
                r_value,
                operation,
                ..
            } => {
                if let AssignmentTarget::Sequence(_) = l_value.target {
                    return Err(NameResolutionError::SequenceTargetNotAllowed { span: loc.span });
                }

                self.resolve_target(l_value)?;
                // Reading the old value goes through the target's getter. Member targets
                // recorded theirs already, identifiers are read directly, and sequences
                // were rejected above.
                if let AssignmentTarget::Index { .. } = l_value.target {
                    let getter = self.use_name("[]", l_value.span)?;
                    self.getters.insert(l_value.id, getter);
                    self.record_use_site(l_value.id);
                }
                self.resolve(r_value)?;

                let in_place_op_name = format!("{operation}=");
                // Ask the scope tree directly: an empty list isn't an error here.
                let in_place_candidates = self.scopes.candidates(&in_place_op_name, &self.symbols);
                let candidates = self.scopes.candidates(operation, &self.symbols);

                if in_place_candidates.0.is_empty() && candidates.0.is_empty() {
                    return Err(NameResolutionError::UnknownName {
                        name: operation.clone(),
                        suggestion: None,
                        // The operator has no span of its own, so point at the whole assignment.
                        span: loc.span,
                    });
                }

                in_place_candidates
                    .iter()
                    .chain(candidates.iter())
                    .flatten()
                    .for_each(|op| self.record_use(*op));

                self.record_use_site(loc.id);
                self.augmented.insert(
                    loc.id,
                    AugmentedCandidates {
                        in_place: in_place_candidates,
                        operator: candidates,
                    },
                );
            }
        }
        Ok(())
    }

    /// Resolves a name written in the code, as `x` in `x + 1`: every
    /// candidate it could mean. One that nothing declares is reported, and
    /// resolves to none.
    fn use_written_name(&mut self, name: &str, span: Span) -> Candidates {
        let candidates = self.use_name(name, span);
        self.or_none(candidates)
    }

    /// Resolves a function name written in the code, as `len` in `xs.len`,
    /// as [`Self::use_function_name`] does. One that no function has is
    /// reported, and resolves to none.
    fn use_written_function_name(&mut self, name: &str, span: Span) -> Candidates {
        let candidates = self.use_function_name(name, span);
        self.or_none(candidates)
    }

    /// The candidates found, or none, recording the error that found none.
    fn or_none(&mut self, found: Result<Candidates, NameResolutionError>) -> Candidates {
        found.unwrap_or_else(|error| {
            self.errors.push(error);
            Candidates(Vec::new())
        })
    }

    /// Resolves a use of `name` from the current scope: every candidate it could
    /// mean, each recorded as a use so closures capture it. Any candidate may be
    /// the one the type pass picks, so all of them are captured.
    fn use_name(&mut self, name: &str, span: Span) -> Result<Candidates, NameResolutionError> {
        let candidates = self.scopes.candidates(name, &self.symbols);

        if candidates.0.is_empty() {
            return Err(self.unknown_name(name, span, |_| true));
        }

        candidates
            .iter()
            .flatten()
            .for_each(|symbol| self.record_use(*symbol));

        Ok(candidates)
    }

    /// Resolves a use of `name` that only functions can answer: the callee of
    /// `xs.f()` and the member in `x.f`. Variables are skipped, so
    /// `let len = 5; xs.len()` reaches the function `len`, and a variable
    /// that isn't a candidate isn't captured either.
    fn use_function_name(
        &mut self,
        name: &str,
        span: Span,
    ) -> Result<Candidates, NameResolutionError> {
        let candidates = self.scopes.candidates(name, &self.symbols);
        let functions = candidates.functions(&self.symbols);

        if functions.0.is_empty() {
            return Err(if candidates.0.is_empty() {
                self.unknown_name(name, span, |kind| kind == BindingKind::Function)
            } else {
                NameResolutionError::VariableIsNotAFunction {
                    name: name.to_string(),
                    span,
                }
            });
        }

        functions
            .iter()
            .flatten()
            .for_each(|symbol| self.record_use(*symbol));

        Ok(functions)
    }

    /// Whether the current scope has a `let`, parameter or loop variable named
    /// `name`. A scope holds a name either as plain bindings or as functions.
    fn has_plain_binding_here(&self, name: &str) -> bool {
        self.scopes
            .current_candidates(name, &self.symbols)
            .iter()
            .any(|&symbol| self.symbols.kind(symbol) == BindingKind::Plain)
    }

    fn declare_function(&mut self, name: String) -> SymbolId {
        let symbol = self.symbols.declare(name, BindingKind::Function);
        self.scopes.bind(symbol, &self.symbols);
        symbol
    }

    /// Declares `struct name { fields }` in the current scope: its name as a type,
    /// its constructor, and a getter and setter per field.
    fn declare_struct(
        &mut self,
        name: &str,
        fields: &[StructField],
        span: Span,
    ) -> Result<StructSymbols, NameResolutionError> {
        // Field types resolve before the struct's own name is bound, so a struct
        // can't refer to itself or to structs declared after it.
        for field in fields {
            self.resolve_type(&field.annotation)?;
        }
        if self.scopes.builtin_type(name, &self.symbols).is_some() {
            return Err(NameResolutionError::StructShadowsBuiltinType {
                name: name.to_string(),
                span,
            });
        }
        if self.scopes.current_type(name, &self.symbols).is_some() {
            return Err(NameResolutionError::StructRedefinition {
                name: name.to_string(),
                span,
            });
        }
        // Field lists are short, so a linear scan beats hashing.
        let mut field_names = Vec::new();
        for field in fields {
            if field_names.contains(&&field.identifier) {
                return Err(NameResolutionError::DuplicateField {
                    field: field.identifier.clone(),
                    struct_name: name.to_string(),
                    span: field.span,
                });
            }
            field_names.push(&field.identifier);
        }
        // The constructor is a declared name, so it follows the same rule as `fn`.
        if self.has_plain_binding_here(name) {
            return Err(NameResolutionError::IllegalStructRedefinition {
                name: name.to_string(),
                span,
            });
        }

        let type_symbol = self.symbols.declare(name.to_string(), BindingKind::Type);
        self.scopes.bind_type(type_symbol);
        let constructor = self.declare_function(name.to_string());
        // Accessors are exempt from that rule: a field name belongs to the struct,
        // so `let x = 5; struct Point { x: Int }` is fine.
        let accessors = fields
            .iter()
            .map(|field| {
                let getter = self.declare_function(field.identifier.clone());
                let setter = self.declare_function(format!("{}=", field.identifier));
                (getter, setter)
            })
            .collect();

        Ok(StructSymbols {
            type_symbol,
            constructor,
            accessors,
        })
    }

    /// Declares the type parameters of a function, as `T` and `U` in
    /// `fn f<T, U>(…)`, as types of the current scope, its parameter scope.
    fn declare_type_parameters(
        &mut self,
        type_parameters: &[TypeParameter],
    ) -> Result<(), NameResolutionError> {
        for (index, parameter) in type_parameters.iter().enumerate() {
            let name = &parameter.name;
            if type_parameters[..index]
                .iter()
                .any(|earlier| earlier.name == *name)
            {
                return Err(NameResolutionError::DuplicateTypeParameter {
                    name: name.clone(),
                    span: parameter.span,
                });
            }
            if self.scopes.builtin_type(name, &self.symbols).is_some() {
                return Err(NameResolutionError::TypeParameterShadowsBuiltinType {
                    name: name.clone(),
                    span: parameter.span,
                });
            }
            let symbol = self.symbols.declare(name.clone(), BindingKind::Type);
            self.scopes.bind_type(symbol);
            self.type_parameters.insert(parameter.id, symbol);
        }
        Ok(())
    }

    /// Resolves every type name in `annotation`. In `Option<(Int, P)>`, that's
    /// `Option`, `Int` and `P`. Checking how many type arguments a name takes
    /// belongs to the type pass.
    fn resolve_type(&mut self, annotation: &TypeExpr) -> Result<(), NameResolutionError> {
        match annotation {
            TypeExpr::Name {
                id,
                name,
                args,
                span,
            } => {
                let symbol = self
                    .scopes
                    .lookup_type(name, &self.symbols)
                    .ok_or_else(|| NameResolutionError::UnknownType {
                        name: name.clone(),
                        span: *span,
                    })?;
                self.type_names.insert(*id, symbol);
                for arg in args {
                    self.resolve_type(arg)?;
                }
            }
            TypeExpr::List { element, .. } => self.resolve_type(element)?,
            TypeExpr::Map { key, value, .. } => {
                self.resolve_type(key)?;
                if let Some(value) = value {
                    self.resolve_type(value)?;
                }
            }
            TypeExpr::Tuple { elements, .. } => {
                for element in elements {
                    self.resolve_type(element)?;
                }
            }
            TypeExpr::Function {
                parameters,
                return_type,
                ..
            } => {
                for parameter in parameters {
                    self.resolve_type(parameter)?;
                }
                if let Some(return_type) = return_type {
                    self.resolve_type(return_type)?;
                }
            }
        }
        Ok(())
    }

    fn lookup(&self, name: &str, span: Span) -> Result<SymbolId, NameResolutionError> {
        self.scopes
            .lookup(name, &self.symbols)
            .ok_or_else(|| self.unknown_name(name, span, |_| true))
    }

    /// The error for a use of `name` that nothing visible declares, suggesting
    /// a visible name of a kind `accept` takes that looks like a typo of it.
    fn unknown_name(
        &self,
        name: &str,
        span: Span,
        accept: impl Fn(BindingKind) -> bool,
    ) -> NameResolutionError {
        NameResolutionError::UnknownName {
            name: name.to_string(),
            suggestion: self.scopes.similar_name(name, &self.symbols, accept),
            span,
        }
    }

    fn declare_pattern(&mut self, pattern: &BindingPatternLocation) {
        match &pattern.pattern {
            BindingPattern::Identifier { identifier, span } => {
                let symbol = self
                    .symbols
                    .declare(identifier.to_owned(), BindingKind::Plain);
                self.scopes.bind(symbol, &self.symbols);
                self.declarations.insert(pattern.id, symbol);
                self.declared_at.insert(symbol, *span);
            }
            BindingPattern::Sequence(items) => {
                for item in items {
                    self.declare_pattern(item);
                }
            }
        }
    }

    fn resolve_target(
        &mut self,
        target: &AssignmentTargetLocation,
    ) -> Result<(), NameResolutionError> {
        match &target.target {
            AssignmentTarget::Identifier {
                identifier, span, ..
            } => {
                let symbol = self.lookup(identifier, *span)?;
                if self.native_slots.contains_key(&symbol) {
                    return Err(NameResolutionError::AssignToBuiltin {
                        name: identifier.clone(),
                        span: *span,
                    });
                }
                if self.symbols.kind(symbol) == BindingKind::Function {
                    return Err(NameResolutionError::AssignToFunction {
                        name: identifier.clone(),
                        span: *span,
                    });
                }
                self.record_use(symbol);
                self.assignments.insert(target.id, symbol);
                self.record_use_site(target.id);
            }
            AssignmentTarget::Sequence(items) => {
                for item in items {
                    self.resolve_target(item)?;
                }
            }
            AssignmentTarget::Index { value, index, .. } => {
                self.resolve(value)?;
                self.resolve(index)?;
                let candidates = self.use_name("[]=", target.span)?;
                self.setters.insert(target.id, candidates);
                self.record_use_site(target.id);
            }
            AssignmentTarget::Member {
                receiver,
                member,
                member_span,
                ..
            } => {
                self.resolve(receiver)?;
                let setter = self.use_function_name(&format!("{member}="), *member_span)?;
                self.setters.insert(target.id, setter);
                let getter = self.use_function_name(member, *member_span)?;
                self.getters.insert(target.id, getter);
                self.record_use_site(target.id);
            }
        }
        Ok(())
    }

    fn in_scope(
        &mut self,
        kind: ScopeKind,
        resolve: impl FnOnce(&mut Self) -> Result<(), NameResolutionError>,
    ) -> Result<(), NameResolutionError> {
        self.scopes.enter_scope(kind);
        let result = resolve(self);
        // Restore visibility on errors as well as successful traversal.
        self.scopes.leave_scope();
        result
    }

    fn resolve_for(
        &mut self,
        iterations: &[ForIteration],
        body: &ForBody,
    ) -> Result<(), NameResolutionError> {
        match iterations.split_first() {
            Some((ForIteration::Iteration { l_value, sequence }, tail)) => {
                // A binder is not visible in its own iterable. Later
                // iterables and guards can see the earlier binders.
                self.resolve(sequence)?;
                self.in_scope(ScopeKind::Block, |resolver| {
                    resolver.declare_pattern(l_value);
                    resolver.resolve_for(tail, body)
                })
            }
            Some((ForIteration::Guard(guard), tail)) => {
                self.resolve(guard)?;
                self.resolve_for(tail, body)
            }
            None => match body {
                ForBody::Block(block) | ForBody::List { expr: block } => self.resolve(block),
                ForBody::Map { key, value, .. } => {
                    self.resolve(key)?;
                    if let Some(value) = value {
                        self.resolve(value)?;
                    }
                    Ok(())
                }
            },
        }
    }
}

impl Candidates {
    /// Whether there are none, as for a name nothing declares.
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// The groups, nearest scope first.
    pub fn iter(&self) -> impl Iterator<Item = &Vec<SymbolId>> {
        self.0.iter()
    }

    /// Candidates made of these groups, nearest scope first.
    pub fn from_groups(groups: Vec<Vec<SymbolId>>) -> Self {
        Self(groups)
    }

    /// Only the functions among these candidates, keeping their order. Scopes
    /// left without a function are dropped.
    fn functions(&self, symbols: &SymbolTable) -> Self {
        Self(
            self.0
                .iter()
                .map(|group| {
                    group
                        .iter()
                        .copied()
                        .filter(|&symbol| symbols.kind(symbol) == BindingKind::Function)
                        .collect::<Vec<_>>()
                })
                .filter(|group| !group.is_empty())
                .collect(),
        )
    }

    /// The newest symbol in the nearest scope. For `x` in
    /// `let x = 1; { let x = 2; x }`: the inner `x`.
    fn innermost(&self) -> SymbolId {
        self.0[0][0]
    }
}

#[cfg(test)]
mod resolver_tests;

#[cfg(test)]
mod test {
    use crate::name_resolution::{Scope, ScopeKind, ScopeTree};
    use crate::symbols::{BindingKind, SymbolTable};

    #[test]
    fn a_scope_looks_up_its_newest_binding() {
        let mut table = SymbolTable::default();
        let first = table.declare("foo".to_string(), BindingKind::Plain);
        let second = table.declare("foo".to_string(), BindingKind::Plain);
        let other = table.declare("another".to_string(), BindingKind::Plain);

        let mut scope = Scope::new(ScopeKind::Block, None, 0);
        scope.bind(first, &table);
        scope.bind(second, &table);
        scope.bind(other, &table);

        // The second binding shadows the first
        assert_eq!(scope.lookup("foo", &table), Some(second));

        // Invalid bindings return None
        assert_eq!(scope.lookup("nope", &table), None);

        // Bindings don't interfere
        assert_eq!(scope.lookup("another", &table), Some(other));
    }

    #[test]
    fn a_scope_that_indexes_its_bindings_finds_what_looking_through_them_does() {
        let mut table = SymbolTable::default();
        let mut scope = Scope::new(ScopeKind::Block, None, 0);
        let mut bound = Vec::new();
        for i in 0..3 * super::INDEXED_FROM {
            let symbol = table.declare(format!("n{}", i % 5), BindingKind::Plain);
            scope.bind(symbol, &table);
            bound.push(symbol);
            for name in ["n0", "n3", "n4", "missing"] {
                let same_named = bound
                    .iter()
                    .rev()
                    .copied()
                    .filter(|&id| table.name(id) == name)
                    .collect::<Vec<_>>();
                assert_eq!(scope.lookup(name, &table), same_named.first().copied());
                assert_eq!(scope.candidates(name, &table), same_named);
            }
        }
        assert!(scope.by_name.is_some());
    }

    #[test]
    fn lookup_searches_enclosing_scopes() {
        let mut table = SymbolTable::default();
        let first = table.declare("foo".to_string(), BindingKind::Plain);
        let middle = table.declare("bar".to_string(), BindingKind::Plain);
        let late = table.declare("baz".to_string(), BindingKind::Plain);

        let mut tree = ScopeTree::new();
        tree.bind(first, &table);
        tree.enter_scope(ScopeKind::Block);
        tree.bind(middle, &table);
        tree.enter_scope(ScopeKind::Block);
        assert_eq!(tree.lookup("foo", &table), Some(first));
        assert_eq!(tree.lookup("bar", &table), Some(middle));
        assert_eq!(tree.lookup("missing", &table), None);

        // Looking further out doesn't move where new bindings go.
        tree.bind(late, &table);
        assert_eq!(tree.lookup("baz", &table), Some(late));
        tree.leave_scope();
        assert_eq!(tree.lookup("baz", &table), None);
        assert_eq!(tree.lookup("bar", &table), Some(middle));
        tree.leave_scope();
        assert_eq!(tree.lookup("foo", &table), Some(first));
        assert_eq!(tree.lookup("bar", &table), None);
    }

    #[test]
    fn inner_bindings_shadow_outer_ones_until_their_scope_ends() {
        let mut table = SymbolTable::default();
        let first = table.declare("foo".to_string(), BindingKind::Plain);
        let second = table.declare("foo".to_string(), BindingKind::Plain);

        let mut tree = ScopeTree::new();
        tree.bind(first, &table);
        tree.enter_scope(ScopeKind::Block);
        tree.bind(second, &table);
        assert_eq!(tree.lookup("foo", &table), Some(second));

        tree.leave_scope();
        assert_eq!(tree.lookup("foo", &table), Some(first));
    }

    #[test]
    fn sibling_scopes_do_not_share_bindings() {
        let mut table = SymbolTable::default();
        let first = table.declare("first".to_string(), BindingKind::Plain);
        let second = table.declare("second".to_string(), BindingKind::Plain);

        let mut tree = ScopeTree::new();
        tree.enter_scope(ScopeKind::Block);
        tree.bind(first, &table);
        tree.leave_scope();
        assert_eq!(tree.lookup("first", &table), None);

        tree.enter_scope(ScopeKind::Block);
        assert_eq!(tree.lookup("first", &table), None);
        tree.bind(second, &table);
        assert_eq!(tree.lookup("second", &table), Some(second));
        tree.leave_scope();
        assert_eq!(tree.lookup("first", &table), None);
        assert_eq!(tree.lookup("second", &table), None);
    }

    #[test]
    #[should_panic(expected = "internal error: scope stack is empty")]
    fn leaving_root_scope_is_rejected() {
        ScopeTree::new().leave_scope();
    }
}
