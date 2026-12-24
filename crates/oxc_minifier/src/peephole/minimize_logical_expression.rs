use oxc_ast::ast::*;
use oxc_compat::ESFeature;
use oxc_span::{ContentEq, GetSpan, SPAN};

use crate::TraverseCtx;

use super::PeepholeOptimizations;

impl<'a> PeepholeOptimizations {
    pub fn minimize_logical_expression(expr: &mut Expression<'a>, ctx: &mut TraverseCtx<'a>) {
        let Expression::LogicalExpression(e) = expr else { return };
        // `x && x`, `x || x` and `x ?? x` all return the first value when
        // reading the binding again cannot run user code.
        if let (Expression::Identifier(left), Expression::Identifier(right)) = (&e.left, &e.right)
            && left.name == right.name
            && let Some(binding) = Self::collapsible_local(left, ctx)
            && ctx.scoping().get_reference(right.reference_id()).symbol_id() == Some(binding)
        {
            let span = e.span;
            ctx.replace_expression_with(expr, |old, ctx| {
                Self::preserve_indirect_access_if_needed(
                    span,
                    Self::take_logical_left(old, ctx),
                    ctx,
                )
            });
            return;
        }
        Self::try_compress_is_null_or_undefined(expr, ctx);
        Self::try_compress_logical_expression_to_assignment_expression(expr, ctx);
    }

    /// Compress `foo === null || foo === undefined` into `foo == null`.
    ///
    /// `foo === null || foo === undefined` => `foo == null`
    /// `foo !== null && foo !== undefined` => `foo != null`
    ///
    /// Also supports `(a = foo.bar) === null || a === undefined` which commonly happens when
    /// optional chaining is lowered. (`(a=foo.bar)==null`)
    ///
    /// This compression assumes that `document.all` is a normal object.
    /// If that assumption does not hold, this compression is not allowed.
    /// - `document.all === null || document.all === undefined` is `false`
    /// - `document.all == null` is `true`
    fn try_compress_is_null_or_undefined(slot: &mut Expression<'a>, ctx: &mut TraverseCtx<'a>) {
        let Expression::LogicalExpression(expr) = slot else { unreachable!() };
        let expr = expr.as_mut();
        let (find_op, replace_op) = match expr.operator {
            LogicalOperator::Or => (BinaryOperator::StrictEquality, BinaryOperator::Equality),
            LogicalOperator::And => (BinaryOperator::StrictInequality, BinaryOperator::Inequality),
            LogicalOperator::Coalesce => return,
        };
        // Fold either the whole pair or the trailing pair of a longer chain.
        if !Self::compress_nullish_pair(
            &mut expr.left,
            &expr.right,
            expr.span,
            find_op,
            replace_op,
            ctx,
        ) {
            let Expression::LogicalExpression(left) = &mut expr.left else { return };
            if left.operator != expr.operator {
                return;
            }
            let span = left.right.span().merge_within(expr.right.span(), expr.span).unwrap_or(SPAN);
            if !Self::compress_nullish_pair(
                &mut left.right,
                &expr.right,
                span,
                find_op,
                replace_op,
                ctx,
            ) {
                return;
            }
            left.span = expr.span;
        }
        ctx.replace_expression_with(slot, Self::take_logical_left);
    }

    fn compress_nullish_pair(
        left_slot: &mut Expression<'a>,
        right: &Expression<'a>,
        span: Span,
        find_op: BinaryOperator,
        replace_op: BinaryOperator,
        ctx: &mut TraverseCtx<'a>,
    ) -> bool {
        enum Nullish {
            Null(Span),
            Undefined,
        }

        let (Expression::BinaryExpression(left), Expression::BinaryExpression(right)) =
            (&*left_slot, right)
        else {
            return false;
        };
        if left.operator != find_op || right.operator != find_op {
            return false;
        }

        let nullish = |expr: &Expression| {
            if expr.is_null() {
                Some(Nullish::Null(expr.span()))
            } else {
                ctx.is_expression_undefined(expr).then_some(Nullish::Undefined)
            }
        };
        let (value, operand, keep_right) = if let Some(value) = nullish(&left.left) {
            (value, &left.right, true)
        } else if let Some(value) = nullish(&left.right) {
            (value, &left.left, false)
        } else {
            return false;
        };
        let Some(id) = Self::extract_id_or_assign_to_id(operand) else { return false };
        let Some((null_span, ())) = Self::commutative_pair(
            (&right.left, &right.right),
            |expr| match value {
                Nullish::Null(span) => ctx.is_expression_undefined(expr).then_some(span),
                Nullish::Undefined => expr.is_null().then_some(expr.span()),
            },
            |expr| expr.is_specific_id(id.name).then_some(()),
        ) else {
            return false;
        };

        ctx.replace_expression_with(left_slot, |old, ctx| {
            let Expression::BinaryExpression(binary) = old else { unreachable!() };
            let binary = binary.unbox();
            let (operand, discard) =
                if keep_right { (binary.right, binary.left) } else { (binary.left, binary.right) };
            ctx.drop_expression(&discard);
            Expression::new_binary_expression(
                span,
                operand,
                replace_op,
                Expression::new_null_literal(null_span, ctx),
                ctx,
            )
        });
        true
    }

    /// Returns `true` if the assignment target and expression have no side effect for *evaluation* and points to the same reference.
    ///
    /// Evaluation here means `Evaluation` in the spec.
    /// <https://tc39.es/ecma262/multipage/syntax-directed-operations.html#sec-evaluation>
    ///
    /// Matches the following cases (`a` can be `this`):
    ///
    /// - `a`, `a`
    /// - `a.b`, `a.b`
    /// - `a["b"]`, `a["b"]`
    /// - `a[0]`, `a[0]`
    pub fn has_no_side_effect_for_evaluation_same_target(
        assignment_target: &AssignmentTarget<'a>,
        expr: &Expression,
        ctx: &TraverseCtx<'a>,
    ) -> bool {
        if let (
            AssignmentTarget::AssignmentTargetIdentifier(write_id_ref),
            Expression::Identifier(read_id_ref),
        ) = (assignment_target, expr)
        {
            return write_id_ref.name == read_id_ref.name;
        }
        if let Some(write_expr) = assignment_target.as_member_expression() {
            if let MemberExpression::ComputedMemberExpression(e) = write_expr
                && !matches!(
                    e.expression,
                    Expression::StringLiteral(_) | Expression::NumericLiteral(_)
                )
            {
                return false;
            }
            let has_same_object = match &write_expr.object() {
                // It should also return false when the reference might refer to a reference value created by a with statement
                // when the minifier supports with statements
                Expression::Identifier(ident) => !ctx.is_global_reference(ident),
                Expression::ThisExpression(_) => {
                    expr.as_member_expression().is_some_and(|read_expr| {
                        matches!(read_expr.object(), Expression::ThisExpression(_))
                    })
                }
                _ => false,
            };
            if !has_same_object {
                return false;
            }
            if let Some(read_expr) = expr.as_member_expression() {
                return write_expr.content_eq(read_expr);
            }
        }
        false
    }

    /// Returns `true` if `read_expr <op> (target = value)` can be compressed to
    /// `target <op>= value`, where `<op>` is `||`, `&&`, or `??`.
    ///
    /// On top of [`Self::has_no_side_effect_for_evaluation_same_target`], this
    /// requires that `target`'s object binding cannot be mutated. Unlike the
    /// `a = a + b` -> `a += b` compression (where the target is captured *before*
    /// the right-hand side runs), the logical form reads `target` first and only
    /// then evaluates the write target, so `<op>=` — which captures the object
    /// once — would write to a different object if reading `target` reassigns its
    /// object (e.g. `x.y || (x.y = 3)` where the getter of `x.y` sets `x`).
    /// <https://github.com/oxc-project/oxc/issues/16647>
    pub fn can_compress_to_logical_assignment(
        assignment_target: &AssignmentTarget<'a>,
        read_expr: &Expression,
        ctx: &TraverseCtx<'a>,
    ) -> bool {
        Self::has_no_side_effect_for_evaluation_same_target(assignment_target, read_expr, ctx)
            && !Self::member_object_may_be_mutated(assignment_target, ctx)
    }

    /// Compress `a || (a = b)` to `a ||= b`
    ///
    /// Also `a || (foo, bar, a = b)` to `a ||= (foo, bar, b)`
    fn try_compress_logical_expression_to_assignment_expression(
        expr: &mut Expression<'a>,
        ctx: &mut TraverseCtx<'a>,
    ) {
        if !ctx.supports_feature(ESFeature::ES2021LogicalAssignmentOperators) {
            return;
        }
        let Expression::LogicalExpression(e) = expr else { return };
        let LogicalExpression { span, operator, left, right, .. } = e.as_mut();
        match right {
            Expression::SequenceExpression(sequence_expr) => {
                let Some(Expression::AssignmentExpression(assignment_expr)) =
                    Self::last_expression_in_sequence(sequence_expr)
                else {
                    return;
                };
                if assignment_expr.operator != AssignmentOperator::Assign
                    || !Self::can_compress_to_logical_assignment(&assignment_expr.left, left, ctx)
                {
                    return;
                }

                let Some(Expression::AssignmentExpression(assignment_expr)) =
                    Self::pop_expression_from_sequence(sequence_expr)
                else {
                    unreachable!()
                };

                let AssignmentExpression { left: assign_left, right: assign_right, .. } =
                    assignment_expr.unbox();
                sequence_expr.expressions.push(assign_right);
                Self::compact_sequence(right, ctx);
                ctx.replace_expression_with(expr, |old, ctx| {
                    let Expression::LogicalExpression(old) = old else { unreachable!() };
                    let old = old.unbox();
                    let value = ctx.new_assignment_expression(
                        old.span,
                        old.operator.to_assignment_operator(),
                        assign_left,
                        old.right,
                    );
                    ctx.drop_expression(&old.left);
                    value
                });
            }
            Expression::AssignmentExpression(assignment_expr) => {
                if assignment_expr.operator != AssignmentOperator::Assign
                    || !Self::can_compress_to_logical_assignment(&assignment_expr.left, left, ctx)
                {
                    return;
                }

                assignment_expr.span = *span;
                ctx.set_assignment_operator(assignment_expr, operator.to_assignment_operator());
                ctx.replace_expression_with(expr, Self::take_logical_right);
            }
            _ => {}
        }
    }
}
