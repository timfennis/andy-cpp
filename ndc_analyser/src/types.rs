use bounds::Bounds;
use ndc_core::collections::{HashMap, HashSet};
use ndc_core::{Builtins, StaticType, TypeVar};
use ndc_lexer::Span;
use ndc_resolver::SymbolId;
use std::rc::Rc;

mod bounds;
mod literals;
mod store;
mod unify;

pub(crate) use literals::Listed;
pub(crate) use store::LeftBody;

use store::Undo;
use unify::Deferred;

/// The type of every value the name resolver declared, keyed by its symbol.
/// A value keeps its type: an assignment must fit it. A built-in's type is
/// the one [`Builtins`] gives for its slot, which may only be worked out when
/// it's first asked for.
pub(crate) struct TypeTable {
    types: HashMap<SymbolId, StaticType>,
    builtins: Rc<dyn Builtins>,
    /// The global slot of each built-in's symbol.
    builtin_slots: HashMap<SymbolId, usize>,
}

impl Default for TypeTable {
    /// A table of no built-ins.
    fn default() -> Self {
        Self::with_builtins(
            Rc::new(Vec::<(String, StaticType, Option<ndc_core::Intrinsic>)>::new()),
            HashMap::default(),
        )
    }
}

impl std::fmt::Debug for TypeTable {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("TypeTable")
            .field("types", &self.types)
            .field("builtin_slots", &self.builtin_slots)
            .finish_non_exhaustive()
    }
}

impl TypeTable {
    /// A table whose built-ins are `builtins`, each under the symbol
    /// `builtin_slots` gives its slot.
    pub(crate) fn with_builtins(
        builtins: Rc<dyn Builtins>,
        builtin_slots: HashMap<SymbolId, usize>,
    ) -> Self {
        Self {
            types: HashMap::default(),
            builtins,
            builtin_slots,
        }
    }

    /// The global slot of `symbol`, if it's a built-in's.
    pub(crate) fn builtin_slot(&self, symbol: SymbolId) -> Option<usize> {
        self.builtin_slots.get(&symbol).copied()
    }

    /// The type parameters `symbol`'s signature declares, if it's a
    /// built-in's, in the order `f::<…>` binds them in.
    pub(crate) fn builtin_type_parameters(
        &self,
        symbol: SymbolId,
    ) -> Option<std::borrow::Cow<'_, [StaticType]>> {
        let slot = self.builtin_slot(symbol)?;
        Some(self.builtins.type_parameters(slot))
    }

    /// Records the type of a value the resolver declared. A function's
    /// placeholder type is replaced this way once its body is analysed.
    pub(crate) fn declare(&mut self, symbol: SymbolId, typ: StaticType) {
        self.types.insert(symbol, typ);
    }

    pub(crate) fn get_type(&self, symbol: SymbolId) -> &StaticType {
        if let Some(typ) = self.types.get(&symbol) {
            return typ;
        }
        let slot = self
            .builtin_slot(symbol)
            .expect("internal error: a value is analysed after its declaration");
        self.builtins.static_type(slot)
    }

    /// Replaces the settled type variables in every value's type with what
    /// they stand for. Unless `open` allows it, as after a REPL line, none
    /// is left unsettled. A built-in's type holds no type variables.
    pub(crate) fn resolve_all(&mut self, vars: &TypeVars, open: bool) {
        for typ in self.types.values_mut() {
            *typ = vars.resolve(typ);
            debug_assert!(open || !typ.has_vars(), "unsettled type variable in {typ}");
        }
    }
}

/// What each type variable of the analysis stands for once something settled
/// it. In `let xs = []; xs[0] = 1;`, the element type of `xs` is a variable
/// that the assignment settles as `Int`.
#[derive(Debug, Default)]
pub(crate) struct TypeVars {
    /// What each variable stands for, once settled.
    solutions: Vec<Option<StaticType>>,
    /// What each variable becomes if nothing settles it: `Unknown`, as
    /// for what `[]` holds, or `Any` for a literal's type whose values
    /// don't say what it is, or a failed check's type: see
    /// [`Self::fall_back_as_errors`].
    fallbacks: Vec<StaticType>,
    /// The variables in the order they were settled, so a [`store::Snapshot`] can
    /// unsettle the ones settled after it, and the solver can tell which
    /// ones were settled since it last looked.
    trail: Vec<TypeVar>,
    /// How deep in generic functions each variable belongs: 0 for the
    /// program's top level, 1 for the body of a top-level `fn`. A variable
    /// that a function's body made but that something outside it now refers
    /// to, like `n` in `let xs = []; fn f(n) { xs.push(n) }`, belongs outside.
    levels: Vec<u32>,
    /// The level new variables get.
    level: u32,
    /// What each variable may stand for beyond what unifying says, which
    /// settling it checks: the type of the literal `1` is an `Int`, a
    /// `Float` or a `Number`.
    bounds: Vec<Bounds>,
    /// What was changed since the variables were made, other than what the
    /// trail says was settled, so a [`store::Snapshot`] can take it back.
    undo: Vec<Undo>,
    /// The variables that got a bound, in the order they got it, which are
    /// the types of literals: one list for the program, and one for each
    /// generic function's body being analysed, innermost last. See
    /// [`Self::list_literal`].
    literals: Vec<Vec<TypeVar>>,
    /// How many literals' types were left the last time
    /// [`Self::prune_literals`] pruned them.
    literals_after_pruning: usize,
    /// How many [`store::Snapshot`]s are open. While one is, a rollback can
    /// unsettle a variable, so a settled literal isn't settled for good.
    open_snapshots: u32,
    /// Where each literal holding values is, keyed by the type its elements
    /// were made as: the whole of `[1, "a"]`, or of an `if`.
    literal_spans: HashMap<TypeVar, Span>,
    /// The literals settled as [`StaticType::Error`] because their values
    /// share no type, which the analyser reports.
    unshared: Vec<(TypeVar, Unshared)>,
    /// The types of the `if`s and `match`es whose branches aren't known yet:
    /// see [`Self::mark_join`].
    joins: HashSet<TypeVar>,
    /// Those an `Any` was expected of.
    expects_any: Vec<TypeVar>,
    /// While [`Self::bind_arguments`] runs, the values passed for the type
    /// parameters, which decide them once every argument is in.
    deferred: Option<Deferred>,
    /// The variables made as what an empty `[]`, `%{}` or `None` holds, in
    /// the order they were made: see [`Self::fresh_contents`].
    contents: Vec<TypeVar>,
    /// The variables a function's body has for the type parameters it
    /// declares, as `V` in `fn f<K, V>(m: %{K: V})`, and those they were
    /// made the same as: see [`Self::mark_type_parameter`].
    type_parameters: HashSet<TypeVar>,
}

/// Two values of a literal that share no type, as `1` and `"a"` in `[1,
/// "a"]`, each with where it is, and where the literal is.
#[derive(Debug, Clone)]
pub(crate) struct Unshared {
    /// The literal's element type, as it was made.
    pub(crate) literal: TypeVar,
    pub(crate) first: (StaticType, Span),
    pub(crate) second: (StaticType, Span),
    pub(crate) span: Span,
}

#[cfg(test)]
mod tests {
    use super::TypeVars;
    use ndc_core::StaticType;
    use ndc_core::collections::HashSet;
    use ndc_lexer::Span;

    fn span() -> Span {
        Span::synthetic()
    }

    #[test]
    fn an_attempt_keeps_what_it_settled_only_when_it_succeeds() {
        let mut vars = TypeVars::default();
        let var = vars.fresh();
        assert!(!vars.attempt(|vars| vars.unify(&var, &StaticType::int()) && false));
        assert_eq!(vars.resolve(&var), var);
        assert!(vars.attempt(|vars| vars.unify(&var, &StaticType::int())));
        assert_eq!(vars.resolve(&var), StaticType::int());
    }

    #[test]
    fn a_probe_takes_back_what_it_settled_and_made() {
        let mut vars = TypeVars::default();
        let var = vars.fresh();
        let made = vars.probe(|vars| {
            vars.fresh();
            vars.unify(&var, &StaticType::int())
        });
        assert!(made);
        assert_eq!(vars.resolve(&var), var);
        assert_eq!(vars.count(), 1);
    }

    /// The literals listed in all the batch's lists that are still to settle.
    fn unsettled(vars: &mut TypeVars) -> Vec<ndc_core::TypeVar> {
        vars.unsettled_literals(super::Listed::InBatch, |_, _| true)
    }

    #[test]
    fn a_body_closed_in_a_snapshot_keeps_a_literal_a_rollback_unsettles() {
        let mut vars = TypeVars::default();
        let body = vars.enter_level();
        let StaticType::Var(literal) = vars.fresh_number(span()) else {
            unreachable!("a literal's type is a variable");
        };
        let left = vars.leave_level(body);
        vars.probe(|vars| {
            assert!(vars.unify(&StaticType::Var(literal), &StaticType::int()));
            vars.close_body_literals(left);
        });
        // The rollback unsettled it, so it's still a literal to settle, and
        // still listed.
        assert_eq!(unsettled(&mut vars), vec![literal]);
    }

    #[test]
    fn a_body_closed_outside_a_snapshot_drops_its_settled_literals() {
        let mut vars = TypeVars::default();
        let body = vars.enter_level();
        let settled = vars.fresh_number(span());
        let StaticType::Var(open) = vars.fresh_number(span()) else {
            unreachable!("a literal's type is a variable");
        };
        let left = vars.leave_level(body);
        assert!(vars.unify(&settled, &StaticType::int()));
        vars.close_body_literals(left);
        assert_eq!(vars.literals, vec![vec![open]]);
    }

    #[test]
    fn literals_are_pruned_only_with_no_body_or_snapshot_open() {
        let mut vars = TypeVars::default();
        for _ in 0..100 {
            let literal = vars.fresh_number(span());
            assert!(vars.unify(&literal, &StaticType::int()));
        }
        let listed = |vars: &TypeVars| vars.literals.iter().map(Vec::len).sum::<usize>();
        vars.probe(TypeVars::prune_literals);
        assert_eq!(listed(&vars), 100, "pruned in a snapshot");
        let body = vars.enter_level();
        vars.prune_literals();
        assert_eq!(listed(&vars), 100, "pruned in a body");
        let left = vars.leave_level(body);
        vars.close_body_literals(left);
        vars.prune_literals();
        assert_eq!(listed(&vars), 0);
    }

    #[test]
    fn a_rollback_takes_back_a_lowered_level() {
        let mut vars = TypeVars::default();
        let body = vars.enter_level();
        let StaticType::Var(var) = vars.fresh() else {
            unreachable!("a fresh type is a variable");
        };
        let left = vars.leave_level(body);
        vars.probe(|vars| vars.lower_to_current(&StaticType::Var(var)));
        assert!(vars.is_generalizable(var));
        vars.lower_to_current(&StaticType::Var(var));
        assert!(!vars.is_generalizable(var));
        vars.close_body_literals(left);
    }

    #[test]
    fn a_rollback_takes_back_a_fallback() {
        let mut vars = TypeVars::default();
        let var = vars.fresh();
        vars.probe(|vars| vars.fall_back_as_errors(&var));
        vars.settle_from(0, &HashSet::default());
        assert_eq!(vars.resolve(&var), StaticType::Unknown);
    }

    #[test]
    fn a_number_literal_is_a_number_or_any() {
        let mut vars = TypeVars::default();
        for typ in [
            StaticType::int(),
            StaticType::float(),
            StaticType::number(),
            StaticType::Any,
        ] {
            let literal = vars.fresh_number(span());
            assert!(vars.try_unify(&literal, &typ), "{typ}");
        }
        let literal = vars.fresh_number(span());
        assert!(!vars.try_unify(&literal, &StaticType::string()));
    }

    #[test]
    fn a_literal_holds_what_each_value_fits() {
        let mut vars = TypeVars::default();
        let number = vars.fresh_number(span());
        let element = vars.fresh_holding(
            vec![(number.clone(), span()), (StaticType::float(), span())],
            span(),
        );
        assert!(!vars.try_unify(&element, &StaticType::string()));
        assert!(vars.try_unify(&element, &StaticType::float()));
        // Holding a Float made the number a Float too.
        assert_eq!(vars.resolve(&number), StaticType::float());
    }

    #[test]
    fn a_rollback_takes_back_the_bounds_another_variable_got() {
        let mut vars = TypeVars::default();
        let literal = vars.fresh_number(span());
        let other = vars.fresh();
        vars.probe(|vars| {
            assert!(vars.unify(&literal, &other));
            // `other` is the literal now, so it can't be a String.
            assert!(!vars.try_unify(&other, &StaticType::string()));
        });
        assert!(vars.try_unify(&other, &StaticType::string()));
    }

    #[test]
    fn a_literal_defaults_to_what_its_values_share() {
        let mut vars = TypeVars::default();
        let number = vars.fresh_number(span());
        let StaticType::Var(element) = vars.fresh_holding(
            vec![(number, span()), (StaticType::float(), span())],
            span(),
        ) else {
            unreachable!("a literal's type is a variable");
        };
        assert_eq!(
            vars.literal_defaults(element),
            Some(vec![StaticType::float()])
        );
        // Values that share no type are an error.
        let StaticType::Var(mixed) = vars.fresh_holding(
            vec![(StaticType::string(), span()), (StaticType::int(), span())],
            span(),
        ) else {
            unreachable!("a literal's type is a variable");
        };
        vars.settle_with_fallbacks(&[mixed]);
        assert_eq!(vars.resolve(&StaticType::Var(mixed)), StaticType::Error);
        let unshared = vars.take_unshared();
        assert_eq!(unshared.len(), 1);
        assert_eq!(
            (&unshared[0].first.0, &unshared[0].second.0),
            (&StaticType::string(), &StaticType::int())
        );
    }
}
