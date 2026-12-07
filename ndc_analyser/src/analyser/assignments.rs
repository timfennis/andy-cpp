use super::Analyser;
use super::solver::{CallSite, Origin};
use crate::error::AnalysisError;
use crate::overloads::CallKind;
use itertools::izip;
use ndc_core::{NodeId, StaticType, TypeCtor};
use ndc_lexer::Span;
use ndc_parser::{AssignmentTarget, AssignmentTargetLocation, ExpressionLocation};
use ndc_resolver::SymbolId;

impl Analyser {
    /// Analyses `l_value op= r_value` as `l_value = op(l_value, r_value)`,
    /// which also picks the in-place overload (`+=`) where it does the same
    /// as the operator.
    pub(super) fn analyse_op_assignment(
        &mut self,
        id: NodeId,
        l_value: &AssignmentTargetLocation,
        r_value: &ExpressionLocation,
        operation: &str,
        span: Span,
    ) -> StaticType {
        let stored_type = self.analyse_assignment_target(l_value, span);
        let right_type = self.analyse_expr(r_value);
        // The operator is a call like any other, and the in-place overload is
        // picked along with it (see `record_pick`): every in-place native has
        // its operator.
        let result = self.constrain_call(
            CallSite::OpAssignment(id),
            vec![
                self.vars.resolve(&stored_type),
                self.vars.resolve(&right_type),
            ],
            CallKind::of_operator(operation),
            operation,
            span,
        );
        self.validate_assignment_write(l_value, &stored_type, &result, span);
        StaticType::unit()
    }

    /// Records where an assignment stores its value, and returns the type of
    /// what is stored there.
    pub(super) fn analyse_assignment_target(
        &mut self,
        lvalue: &AssignmentTargetLocation,
        span: Span,
    ) -> StaticType {
        match &lvalue.target {
            AssignmentTarget::Identifier { .. } => {
                let symbol = self.resolver.assigned_symbol(lvalue.id);
                self.picks.variables.insert(lvalue.id, symbol);
                self.types.get_type(symbol).clone()
            }
            AssignmentTarget::Index { index, value } => {
                // The container before the index, in source order like the resolver.
                let container = self.analyse_expr(value);
                let index_type = self.analyse_expr(index);
                // `xs[i] op= v` reads the old value with `[]`, so the value
                // written has the type that reading gives. A plain write
                // stores a value whose type the write settles.
                let stored = match self.resolver.getter_candidates(lvalue.id) {
                    Some(_) => self.constrain_index_read(
                        CallSite::Getter(lvalue.id),
                        vec![container.clone(), index_type.clone()],
                        index,
                        CallKind::Regular,
                        span,
                    ),
                    None => self.vars.fresh(),
                };
                // `xs[i] = v` is the call `[]=(xs, i, v)`, which waits for
                // the value's type when nothing else picks the overload.
                self.constrain_call(
                    CallSite::Setter(lvalue.id),
                    vec![container, index_type, stored.clone()],
                    CallKind::Regular,
                    "[]=",
                    span,
                );
                stored
            }
            // What `(a, b) = …` can store is a tuple of what each target can.
            AssignmentTarget::Sequence(seq) => StaticType::Tuple(
                seq.iter()
                    .map(|sub_lvalue| self.analyse_assignment_target(sub_lvalue, span))
                    .collect(),
            ),
            AssignmentTarget::Member {
                receiver,
                member,
                member_span,
            } => {
                // `p.x = v` stores through `x=(p, v)`, and what it stores
                // has the type `x(p)` reads.
                let receiver_type = self.analyse_expr(receiver);
                let stored = self.constrain_call(
                    CallSite::Getter(lvalue.id),
                    vec![receiver_type.clone()],
                    CallKind::Regular,
                    member,
                    *member_span,
                );
                self.constrain_call(
                    CallSite::FieldSetter(lvalue.id),
                    vec![receiver_type, stored.clone()],
                    CallKind::Regular,
                    &format!("{member}="),
                    *member_span,
                );
                stored
            }
        }
    }

    /// An index expression typed as a range (e.g. `0..2`) selects a slice
    /// of the container rather than a single element.
    pub(super) fn index_type_is_slice(index_type: &StaticType) -> bool {
        index_type.fits(&StaticType::range()) || index_type.fits(&StaticType::range_from())
    }

    /// Whether a value of `value_type` can be stored where values of
    /// `stored_type` are kept, settling type variables on the way: in
    /// `let xs = []; xs[0] = 1`, the write settles the element type of `xs`
    /// as `Int`. The stored type never widens to fit the value. An `Any`
    /// value only fits where an `Any` is kept: it takes a cast to be stored
    /// as anything else.
    pub(super) fn accepts_write(
        &mut self,
        stored_type: &StaticType,
        value_type: &StaticType,
    ) -> bool {
        // A write passes the value where a value of the stored type is
        // expected, as a call passes an argument: `let xs: [Int] = []`
        // settles the list's elements as Ints.
        self.vars
            .attempt(|vars| vars.bind_argument(stored_type, value_type))
    }

    /// Checks that a value of `value_type` can be stored where values of
    /// `stored_type` are kept, as [`Self::accepts_write`], and reports it
    /// where it can't. A constraint that waited settles the type it gave
    /// out this way, which code analysed meanwhile may have settled already.
    pub(super) fn check_write(
        &mut self,
        stored_type: &StaticType,
        value_type: &StaticType,
        span: Span,
    ) {
        if !self.accepts_write(stored_type, value_type) {
            self.emit_rejected_write(stored_type, value_type, span, None);
        }
    }

    /// Reports that a value of `value_type` can't be stored where values of
    /// `stored_type` are kept. Values that share no type, as the branches
    /// of `if c { 1 } else { "a" }`, are reported as such once they're
    /// settled, unless a later use makes them `Any`s, as `let v: Any = …`
    /// does, so their write is checked again then.
    /// `target` is what's written, if it's a variable or what a function
    /// returns, which the error names and points back to the declaration
    /// of.
    pub(super) fn emit_rejected_write(
        &mut self,
        stored_type: &StaticType,
        value_type: &StaticType,
        span: Span,
        target: Option<WriteTarget>,
    ) {
        if let StaticType::Var(var) = self.vars.resolve(value_type)
            && self.vars.is_literal(var)
            && self.vars.holds_unshared_values(var)
        {
            self.deferred_writes.push(DeferredWrite {
                stored_type: stored_type.clone(),
                value_type: value_type.clone(),
                span,
                target,
                recording: self.recording,
                copied_through: self.copied_through.clone(),
            });
            return;
        }
        let found = self.vars.shown(value_type);
        let expected = self.vars.shown(stored_type);
        let into_variable = matches!(target, Some(WriteTarget::Variable(_)));
        let mut error = match target {
            Some(WriteTarget::Variable(variable)) => AnalysisError::assigned_to_variable(
                self.resolver.symbol_name(variable),
                &found,
                &expected,
                span,
                self.resolver.declared_at(variable),
            ),
            Some(WriteTarget::Return {
                function,
                annotation,
            }) => AnalysisError::returned_from_function(
                function.as_deref(),
                &found,
                &expected,
                span,
                annotation,
            ),
            None => AnalysisError::mismatched_types(&found, &expected, span),
        };
        let value_is_a_number = matches!(
            found,
            StaticType::Named(TypeCtor::Int | TypeCtor::Float | TypeCtor::Number, _)
        );
        if self.vars.has_number_literal(stored_type) && value_is_a_number {
            error = error
                .with_help("A number written without a `.` is an Int, as `0`; `0.0` is a Float");
        } else if into_variable && self.vars.resolve(stored_type) == StaticType::unit() {
            error = error.with_help(
                "For a value that only comes later, start with `None` and assign `Some(…)`",
            );
        } else if expected == StaticType::bool()
            && let Some(help) = how_to_test(&found)
        {
            error = error.with_help(help);
        }
        self.emit(error);
    }

    /// Checks again each write [`Self::emit_rejected_write`] put off whose
    /// value is settled now: as `Any`, the write is reported unless `Any` is
    /// what's stored there, and as values that share no type, it was
    /// reported as such.
    pub(super) fn recheck_deferred_writes(&mut self) {
        if self.deferred_writes.is_empty() {
            return;
        }
        let writes = std::mem::take(&mut self.deferred_writes);
        for write in writes {
            let value = self.vars.resolve(&write.value_type);
            if matches!(value, StaticType::Var(var) if self.vars.is_literal(var)) {
                self.deferred_writes.push(write);
                continue;
            }
            if value.has_errors() {
                continue;
            }
            let recording = std::mem::replace(&mut self.recording, write.recording);
            let copied_through = std::mem::replace(&mut self.copied_through, write.copied_through);
            if !self.accepts_write(&write.stored_type, &write.value_type) {
                self.emit_rejected_write(
                    &write.stored_type,
                    &write.value_type,
                    write.span,
                    write.target,
                );
            }
            self.recording = recording;
            self.copied_through = copied_through;
        }
    }

    /// Checks a value that will be stored through an lvalue against the type
    /// stored there. What the value waited on is solved first, so a mismatch
    /// is the write's: in `x f= 2.5` with an Int `x` and a lambda `f`, it's
    /// the assignment that's wrong, not the lambda's body.
    pub(super) fn validate_assignment_write(
        &mut self,
        lvalue: &AssignmentTargetLocation,
        stored_type: &StaticType,
        value_type: &StaticType,
        span: Span,
    ) {
        self.solve_waiting();
        match &lvalue.target {
            // A variable's error names it and points at its declaration.
            AssignmentTarget::Identifier { .. } => {
                if !self.accepts_write(stored_type, value_type) {
                    let variable = self.resolver.assigned_symbol(lvalue.id);
                    let target = Some(WriteTarget::Variable(variable));
                    self.emit_rejected_write(stored_type, value_type, span, target);
                }
            }
            AssignmentTarget::Member { .. } | AssignmentTarget::Index { .. } => {
                self.check_write(stored_type, value_type, span);
            }
            // Each target gets the element unpacked for it, as in a `let`.
            AssignmentTarget::Sequence(targets) => {
                let StaticType::Tuple(stored_types) = stored_type else {
                    unreachable!("a sequence target stores a tuple")
                };
                let value_types = self.unpack(value_type, targets.len(), span);
                for (target, stored_type, value_type) in izip!(targets, stored_types, value_types) {
                    self.validate_assignment_write(target, stored_type, &value_type, span);
                }
            }
        }
    }
}

/// What a write that doesn't fit stores into, when its error names it and
/// points back to where its type is declared.
#[derive(Debug, Clone)]
pub(super) enum WriteTarget {
    /// A variable a `let` or an assignment writes, as `x` in `x = "a"`.
    Variable(SymbolId),
    /// What a function returns, as annotated at `annotation`: `-> Int` in
    /// `fn f() -> Int { "a" }`. `function` is its name, if it has one.
    Return {
        function: Option<String>,
        annotation: Span,
    },
}

/// A write of values that share no type, put off until they're settled.
#[derive(Debug)]
pub(super) struct DeferredWrite {
    stored_type: StaticType,
    value_type: StaticType,
    span: Span,
    /// What's written, if the error names it.
    target: Option<WriteTarget>,
    recording: Option<SymbolId>,
    copied_through: Option<Origin>,
}

/// How to get a Bool out of a value of type `found`, which isn't one, as
/// `while queue { … }` needs: `not queue.is_empty`.
fn how_to_test(found: &StaticType) -> Option<&'static str> {
    match found {
        StaticType::Named(
            TypeCtor::List
            | TypeCtor::String
            | TypeCtor::Map
            | TypeCtor::Range
            | TypeCtor::Deque
            | TypeCtor::MinHeap
            | TypeCtor::MaxHeap,
            _,
        ) => {
            Some("A collection isn't true or false: `not xs.is_empty` says whether it has elements")
        }
        StaticType::Named(TypeCtor::Int | TypeCtor::Float | TypeCtor::Number, _) => {
            Some("A number isn't true or false: compare it, as in `n != 0`")
        }
        StaticType::Named(TypeCtor::Option, _) => {
            Some("An Option isn't true or false: `x.is_some` says whether it holds a value")
        }
        _ => None,
    }
}
