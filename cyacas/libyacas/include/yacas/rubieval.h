#ifndef YACAS_RUBIEVAL_H
#define YACAS_RUBIEVAL_H

/// \file
/// Evaluation and rule application for the Rubi engine (issue #433).
///
/// Rubi's rules and utility functions are Mathematica code. The engine runs
/// them on engine-form expressions (yacas/rubiform.h) with Mathematica's
/// evaluation model, as far as Rubi needs it.
///
/// Rule application. A rule lhs :> rhs applies to e when lhs matches e
/// (yacas/rubimatch.h) and the conditions in rhs hold. As in Mathematica,
/// the values of the pattern variables are put into rhs by substitution, so
/// a value is never looked up in a scope again, and rhs is then worked
/// through from the outside:
/// - Condition(body, test): test is evaluated; unless it gives True, the
///   match is rejected;
/// - With({x = v, ...}, body): the values are evaluated, all of them before
///   any is put into body;
/// - Module({x, y = v, ...}, body), and Block alike: each local becomes a new
///   symbol x$n, which has the value v if one is given;
/// - anything else is evaluated, and is the result.
/// A rejected match makes the matcher offer the next one, and the rule does
/// not apply when none is left. So a condition that only holds for a later
/// assignment of the pattern variables finds it, as in Mathematica. Of
/// Rubi's 7,391 rules, 6,271 have the form lhs :> body /; test; the others
/// put With or Module between conditions (1,003 and 111 rules).
///
/// Evaluation goes from the leaves up:
/// - Plus, Times, Power, Rational and Complex are made canonical
///   (yacas/rubicanonical.h);
/// - built in: And and Or (left to right, stopping at the first False or
///   True), Not, If, TrueQ, SameQ, UnsameQ, List, CompoundExpression, Set
///   (of a symbol, for Module's locals), With, Module, Block, and MatchQ
///   (with conditions in the pattern). Condition, and the name in
///   Pattern(name, p), are held;
/// - any other call f(...), its arguments evaluated, is tried in turn by:
///   Mathematica's built-in functions (yacas/rubibuiltins.h); the engine's
///   rules for f (yacas/rubirules.h), the first that applies; the yacas
///   function Rubi'f, when there is one, with its arguments as they are:
///   each is wrapped in Hold, so that yacas does not evaluate it again (it
///   would turn Sec(x) into 1/Cos(x)), and the result evaluated again. When
///   none of them gives a value, f(...) stays as it is. Rubi's utility
///   functions are rules (rubi.rep/rules/utilities.m), built-ins or yacas
///   functions (rubi.rep/utilities.ys);
/// - symbols are themselves; Module's locals have their values, and so do
///   symbols that RubiValue records (yacas/rubirules.h) gave one.
/// Nesting deeper than yacas's MaxEvalDepth, counted together with yacas's
/// own evaluation (the engine and yacas functions can call each other),
/// raises an error.

#include "rubimatch.h"

#include <functional>
#include <map>
#include <optional>

class RubiEvaluator {
public:
    explicit RubiEvaluator(LispEnvironment& env);

    LispPtr Evaluate(const LispPtr& aExpression);

    /// The result of the rule aLhs :> aRhs on aExpression, if it applies.
    /// aCommit, when given, is called once the rule applies, before its
    /// result is evaluated: after the match and every condition succeeded.
    std::optional<LispPtr> Apply(const LispPtr& aLhs, const LispPtr& aRhs, const LispPtr& aExpression,
                                 const std::function<void()>& aCommit = {});

    /// RubiMatcher::Match, with conditions in the pattern decided by this
    /// evaluator.
    bool Match(const LispPtr& aPattern, const LispPtr& aExpression, const RubiMatcher::Continuation& aAccept);

    /// aExpression with the bound symbols replaced by their values.
    LispPtr Substitute(const LispPtr& aExpression, const RubiMatcher::Bindings& aBindings) const;

private:
    std::optional<LispPtr> rightHandSide(const LispPtr& r);
    LispPtr scope(const LispString* h, const LispPtr& locals, const LispPtr& body);
    LispPtr logical(const LispString* h, const std::vector<LispPtr>& as);
    LispPtr delegate(const LispString* h, const std::vector<LispPtr>& as);
    LispPtr call(const LispString* h, const std::vector<LispPtr>& as) const;
    LispPtr call(const LispPtr& h, const std::vector<LispPtr>& as) const;
    LispPtr boolean(bool b) const;
    bool isTrue(const LispPtr& e) const;
    bool isFalse(const LispPtr& e) const;

    LispEnvironment& env_;
    std::map<const LispString*, LispPtr> values_; // of Module's locals
    unsigned long fresh_ = 0;

    const LispString *Plus_, *Times_, *Power_, *Rational_, *Complex_;
    const LispString *And_, *Or_, *Not_, *If_, *TrueQ_, *SameQ_, *UnsameQ_, *MatchQ_;
    const LispString *List_, *CompoundExpression_, *Set_, *With_, *Module_, *Block_;
    const LispString *Condition_, *Pattern_, *Hold_, *True_, *False_, *Null_;
};

#endif
