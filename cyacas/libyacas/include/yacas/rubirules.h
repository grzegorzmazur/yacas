#ifndef YACAS_RUBIRULES_H
#define YACAS_RUBIRULES_H

/// \file
/// Rule files, the rule store and dispatch for the Rubi engine (issue #434).
///
/// Rule files. Rules are written in Mathematica's FullForm syntax, with the
/// engine's names (yacas/rubiform.h): f[x, y], compound heads such as
/// Pattern[F, Blank[]][x], integers (-1), reals (2.5, 1.5*^-10), strings,
/// symbols (letters, digits, $, ` and '), and (* comments *). yacas syntax
/// cannot write compound heads, and yacas's Lisp reader splits -1 into - and
/// 1, so the engine reads this itself. A file is a sequence of records
///
///     RubiRule[order, "name", lhs, rhs]
///     RubiValue[symbol, value]
///
/// A RubiRule is a rule: order is its position in Rubi's load order (an
/// integer), name what the step display and the hit counts show. The rule
/// belongs to the head of lhs (Int for Rubi's integration rules, or any
/// other function), and lhs is made canonical when the rule is read, as
/// Mathematica evaluates the left-hand side of lhs := rhs. A RubiValue gives
/// a symbol a value (made canonical), as symbol = value does in Mathematica:
/// where the evaluator meets the symbol, it uses the value. Rubi's rules are
/// in scripts/rubi.rep/rules, written by utils/rubi/rubi_convert.py rules.
///
/// Dispatch. When the evaluator (yacas/rubieval.h) meets f(...) and f has
/// rules, it tries them in order, from the smallest order number, and the
/// first one that applies (yacas/rubieval.h, RubiEvaluator::Apply) gives the
/// result. When none applies, the evaluator goes on as for a function
/// without rules. Rules can be loaded in any sequence: they are kept sorted
/// by order, so lazy loading does not change which rule wins.
///
/// Redefinition. As Mathematica's lhs := rhs replaces a definition with the
/// same left-hand side and conditions in its place, a rule with the same lhs
/// and conditions as one of a smaller order replaces that rule's rhs and
/// name, keeping its order (#565). The conditions are the one after /; and
/// those of the With, Module and Block at the top of rhs, with their
/// variables: Int[(a cos + b sin)^n/sin] /; ... LtQ[n, -1] at line 253 of
/// Rubi's 4.1.5 replaces the rule at line 161 with the same pattern and
/// condition.
///
/// Prefilter. A rule's left-hand side names functions that any expression it
/// matches has to contain: every call in the pattern that is not optional,
/// not a pattern construct and not Plus, Times, Power, Rational or Complex
/// (those can disappear: x_^m_. matches x). Rules whose functions the
/// expression lacks are skipped without matching.
///
/// Lazy loading. RubiDeclareRules(file, f, {g, ...}) registers a rule file
/// for f without reading it; it is read the first time f(...) is dispatched
/// with one of the functions g in it, or with anything when the list is
/// empty. The list should hold every function a rule in the file requires
/// (see Prefilter), or be empty when one of its rules requires none.
///
/// Each rule counts how often it applied (RubiRuleHits(f)). Timing: after
/// RubiTiming(True) each rule also counts its tries and the seconds they
/// took, failed and successful ones apart, including the evaluation nested
/// in them (utility functions in conditions, the right-hand side);
/// RubiRuleTimes(f) gives {{name, tries, seconds failed, seconds applied},
/// ...}, the most time in failed tries first, to find slow conditions (#527).
/// RubiTiming(False) stops it; RubiTiming(True) starts again from zero.
///
/// Steps. RubiTrackSteps(f, limit, log) makes the rules of f that apply from
/// then on count as steps, as Rubi counts the integration rules (Int) that
/// apply. A step counts when the rule's match and conditions succeeded,
/// before its result is evaluated, so steps come in the order the rules
/// applied. After limit steps (0: no limit) an error is raised. With log
/// True, RubiStepLog() gives {{name, expression}, ...}, each rule with what
/// it applied to. Without, the results of f(...) are remembered (none when
/// no rule applied) together with the steps they took: f(...) coming up
/// again gives the same result at once and counts the same steps. Reading
/// or clearing rules forgets the results. RubiTrackSteps(False, 0, False)
/// stops all this; RubiStepCount() gives the steps so far.
///
/// As in Rubi, a rule that applies while $StepCounter has a value other
/// than an integer (Null in IntHide's Block) is not counted or logged, and
/// neither is a rule that holds ShowStep, Identity, DeactivateTrig,
/// Defer[Int], Unintegrable, CannotIntegrate or Preprocess, which Rubi's
/// ModifyRule leaves uncounted; the limit counts them.

#include "lispobject.h"

#include <optional>
#include <string>

class LispEnvironment;
class LispString;
class RubiEvaluator;

/// The expression written in aText, in FullForm syntax.
LispPtr RubiFromFullForm(LispEnvironment& aEnvironment, const std::string& aText);

/// Define the rules of the RubiRule records in aText, and the values of its
/// RubiValue records; how many rules there were. The local variables of
/// With, Module and Function in right-hand sides and values are renamed x$,
/// so that they don't capture the symbols of a pattern variable's value, as
/// Mathematica renames them.
std::size_t RubiDefineRules(LispEnvironment& aEnvironment, const std::string& aText);

/// The value a RubiValue record gave aSymbol, if any.
const LispPtr* RubiValueOf(LispEnvironment& aEnvironment, const LispString* aSymbol);

/// Whether f has rules, read or not.
bool RubiHasRules(LispEnvironment& aEnvironment, const LispString* f);

/// The result of the first of aExpression's head's rules that applies.
std::optional<LispPtr> RubiDispatch(LispEnvironment& aEnvironment, RubiEvaluator& aEvaluator,
                                    const LispPtr& aExpression);

#endif
