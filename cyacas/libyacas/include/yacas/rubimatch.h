#ifndef YACAS_RUBIMATCH_H
#define YACAS_RUBIMATCH_H

/// \file
/// Pattern matching for the Rubi engine (issue #430; flat/orderless
/// matching, optional arguments and conditions follow in #431-#433).
///
/// Patterns are engine-form expressions (yacas/rubiform.h) in Mathematica's
/// FullForm:
/// - Blank() matches any expression; Blank(h) matches an expression whose
///   head is h. Atoms have Mathematica's heads: Integer, Rational, Real,
///   Complex, String and Symbol (Rational(p, q) and Complex(a, b) with
///   numeric parts count as atoms). Rubi's rules only use Blank(Symbol).
/// - Pattern(x, p) matches what p matches and names it x. Where x occurs
///   again, it has to match the same expression (structural equality), and
///   its pattern p again.
/// - Any other expression matches itself: an atom matches an equal atom,
///   a call matches a call with as many arguments whose head and arguments
///   match, in order. A head may be a pattern: a head variable such as
///   F_[x] is the call Pattern(F, Blank())(x), with a compound head (written
///   ((Pattern F (Blank)) x) in yacas's Lisp syntax). A call pattern never
///   matches an atom, and only a call with head Rational or Complex matches
///   an exact number.
///
/// The matcher works on expressions as they are: canonical form
/// (yacas/rubicanonical.h) is the caller's business, for the pattern as
/// well as for the expression, as in Mathematica, which evaluates the
/// left-hand side of a rule when the rule is defined.
///
/// Matching backtracks: Match with a continuation offers the matches one
/// by one, in a fixed order, until the continuation accepts one. Without
/// flat/orderless matching a pattern matches an expression in at most one
/// way, so this matters from #431 on.

#include "lispobject.h"
#include "lispstring.h"

#include <functional>
#include <vector>

class LispEnvironment;

class RubiMatcher {
public:
    struct Binding {
        const LispString* name;
        LispPtr value;
    };
    using Bindings = std::vector<Binding>;

    /// Called with the bindings of a match; returns true to accept it,
    /// false to ask for the next one.
    using Continuation = std::function<bool(const Bindings&)>;

    explicit RubiMatcher(LispEnvironment& env);

    /// The first match of aPattern against aExpression: whether there is
    /// one, its bindings (in the order the variables were bound) in aOut.
    bool Match(const LispPtr& aPattern, const LispPtr& aExpression, Bindings& aOut);

    /// Offer the matches to aAccept until it accepts one; whether it did.
    bool Match(const LispPtr& aPattern, const LispPtr& aExpression, const Continuation& aAccept);

private:
    using Next = std::function<bool()>;

    bool match(const LispPtr& p, const LispPtr& e, const Next& k);
    bool matchPattern(const LispString* name, const LispPtr& p, const LispPtr& e, const Next& k);
    bool matchCall(const LispPtr& p, const LispPtr& e, const Next& k);
    bool matchSequence(const std::vector<LispPtr>& ps, const std::vector<LispPtr>& es, std::size_t i, const Next& k);

    bool hasHead(const LispPtr& e, const LispPtr& h) const;
    bool isAtomicNumber(const LispPtr& e) const;
    bool isNumberAtom(const LispPtr& e) const;
    const LispPtr* bound(const LispString* name) const;

    LispEnvironment& env_;
    const LispString* Pattern_;
    const LispString* Blank_;
    const LispString* Rational_;
    const LispString* Complex_;
    const LispString* Integer_;
    const LispString* Real_;
    const LispString* String_;
    const LispString* Symbol_;
    Bindings bindings_;
};

/// Structural equality of engine expressions (Mathematica's SameQ).
bool RubiSame(const LispPtr& a, const LispPtr& b);

#endif
