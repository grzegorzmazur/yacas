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
///   (yacas/rubicanonical.h); Plus, Times and Power thread over lists;
/// - built in: And and Or (left to right, stopping at the first False or
///   True), Not, If, TrueQ, SameQ, UnsameQ, List, CompoundExpression, Set
///   (of a symbol, for Module's locals), With, Module, Block, and MatchQ
///   (with conditions in the pattern). The test of Condition(p, test), and
///   the name in Pattern(name, p), are held (p is evaluated, as in
///   Mathematica, where Condition evaluates its first argument after all);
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
///   symbols that RubiValue records (yacas/rubirules.h) gave one. A call
///   f(...) of such a symbol is a call of its value.
///
/// Mathematica's language constructs (issue #484), with its holding:
/// - Function(body) with Slot(n) (#n), Function(x, body), Function({x, ...},
///   body) are held; applied, the arguments go into the body (#n of a nested
///   Function stays) and the body is evaluated. A call with a compound head,
///   such as Head(u)(v), evaluates the head first;
/// - Catch(e) gives the value of the first Throw(v) in e. Return(v) leaves
///   the right-hand side of a rule (the rule gives v), Scan, Do and While;
/// - Do(body, {i, a, b}) and the like, While(test, body), Switch(e, form,
///   value, ...) (forms are patterns), Sum and Product (integer bounds),
///   Reap and Sow, AppendTo(s, e) of a local s; ReapList (a Rubi utility)
///   holds its argument, as Rubi declares;
/// - Sequence(...) in the evaluated arguments of a call is spliced into
///   them, so a sequence pattern x__ (yacas/rubimatch.h) put into f(x) gives
///   f with those arguments;
/// - Hold, HoldForm, Defer, Unevaluated hold their argument; RuleDelayed its
///   right-hand side; TimeConstrained(e, ...) is e (no limit); Print does
///   nothing.
/// Nesting deeper than yacas's MaxEvalDepth, counted together with yacas's
/// own evaluation (the engine and yacas functions can call each other),
/// raises an error.

#include "rubimatch.h"

#include <cstddef>
#include <functional>
#include <map>
#include <optional>
#include <string>
#include <utility>
#include <vector>

/// Throw(v) and Return(v) leave the evaluation as these exceptions; Catch,
/// and rule application, Scan, Do and While catch them.
struct RubiThrow {
    LispPtr value;
};
struct RubiReturn {
    LispPtr value;
};
/// A TimeConstrained limit passed; level counts the limits under way from
/// the outermost (#689).
struct RubiTimeout {
    std::size_t level;
};

/// The work the engine does in an environment, counted in evaluations of
/// calls, and the limits TimeConstrained sets on it (#689).
struct RubiWork;

class RubiEvaluator {
public:
    explicit RubiEvaluator(LispEnvironment& env);

    LispPtr Evaluate(const LispPtr& aExpression);

    /// The result of the rule aLhs :> aRhs on aExpression, if it applies.
    /// aCommit, when given, is called once the rule applies, before its
    /// result is evaluated: after the match and every condition succeeded.
    /// The leading conjuncts of a condition at the top of aRhs that are
    /// cheap tests without side effects (FreeQ, IntegerQ, IGtQ, Not of
    /// them, ...) are also tested while aLhs is matched (#572): after each
    /// new binding, the next ones in order whose pattern variables are all
    /// bound. Partial matches that can't satisfy the condition are dropped
    /// early; the matches and what the right-hand side evaluates stay the
    /// same.
    std::optional<LispPtr> Apply(const LispPtr& aLhs, const LispPtr& aRhs, const LispPtr& aExpression,
                                 const std::function<void()>& aCommit = {});

    /// RubiMatcher::Match, with conditions in the pattern decided by this
    /// evaluator.
    bool Match(const LispPtr& aPattern, const LispPtr& aExpression, const RubiMatcher::Continuation& aAccept,
               RubiMatcher::Check* aCheck = nullptr);

    /// aExpression with the bound symbols replaced by their values. A value
    /// put in as an argument is wrapped as RubiEvaluated(value), which
    /// evaluates to the value without going through it again: the values
    /// of pattern variables are evaluated already, and Mathematica doesn't
    /// evaluate them again either (#502). Not in what Hold, HoldForm,
    /// Defer, Unevaluated, Function, Condition and RuleDelayed hold.
    LispPtr Substitute(const LispPtr& aExpression, const RubiMatcher::Bindings& aBindings) const;

    /// f(args), the arguments evaluated already; f a symbol, a pure
    /// function or another expression.
    LispPtr Call(const LispPtr& f, const std::vector<LispPtr>& args);

    /// A new symbol, name$n.
    LispPtr Fresh(const std::string& name);

    /// The value aSymbol has in this evaluation (from Set, or Block while
    /// its body is evaluated), if any.
    const LispPtr* Value(const LispString* aSymbol) const;

private:
    // Substitute, values in arguments marked as evaluated when mark
    LispPtr substitute(const LispPtr& e, const RubiMatcher::Bindings& b, bool mark) const;
    LispPtr apply(const LispString* h, const std::vector<LispPtr>& xs);
    std::optional<LispPtr> construct(const LispString* h, const std::vector<LispPtr>& as, const LispPtr& e);
    LispPtr function(const LispPtr& f, const std::vector<LispPtr>& xs);
    bool iterate(const LispPtr& spec, const std::function<void(const RubiMatcher::Bindings&)>& body);
    std::optional<LispPtr> rightHandSide(const LispPtr& r);
    LispPtr scope(const LispString* h, const LispPtr& locals, const LispPtr& body);
    LispPtr timeConstrained(const std::vector<LispPtr>& as);

    // Block's locals and their values
    using Values = std::vector<std::pair<const LispString*, LispPtr>>;
    Values blockValues(const LispPtr& locals);
    // the values set while it lives, the earlier ones (or none) put back
    // afterwards
    class Dynamic {
    public:
        Dynamic(std::map<const LispString*, LispPtr>& values, const Values& vs);
        ~Dynamic();
        Dynamic(const Dynamic&) = delete;
        Dynamic& operator=(const Dynamic&) = delete;

    private:
        std::map<const LispString*, LispPtr>& values_;
        std::vector<std::pair<const LispString*, std::optional<LispPtr>>> saved_;
    };
    LispPtr logical(const LispString* h, const std::vector<LispPtr>& as);
    LispPtr delegate(const LispString* h, const std::vector<LispPtr>& as);
    LispPtr call(const LispString* h, const std::vector<LispPtr>& as) const;
    LispPtr call(const LispPtr& h, const std::vector<LispPtr>& as) const;
    LispPtr boolean(bool b) const;
    bool isTrue(const LispPtr& e) const;
    bool isFalse(const LispPtr& e) const;

    LispEnvironment& env_;
    RubiWork& work_;
    std::map<const LispString*, LispPtr> values_; // of Module's locals, Block's and Set's
    unsigned long fresh_ = 0;
    std::vector<std::vector<LispPtr>> sown_; // by the Reaps under way

    const LispString *Plus_, *Times_, *Power_, *Rational_, *Complex_;
    const LispString *And_, *Or_, *Not_, *If_, *TrueQ_, *SameQ_, *UnsameQ_, *MatchQ_;
    const LispString *List_, *CompoundExpression_, *Set_, *With_, *Module_, *Block_;
    const LispString *Condition_, *Pattern_, *Hold_, *True_, *False_, *Null_;
    const LispString *Function_, *Slot_, *Catch_, *Throw_, *Return_, *Do_, *While_, *Switch_, *Sum_, *Product_;
    const LispString *Reap_, *Sow_, *AppendTo_, *HoldForm_, *Defer_, *Unevaluated_, *RuleDelayed_;
    // mark substituted values as evaluated (not for rules of a function that
    // holds an argument)
    bool markValues_ = true;
    const LispString *TimeConstrained_, *Print_, *Evaluated_, *Sequence_, *ReapList_;
};

#endif
