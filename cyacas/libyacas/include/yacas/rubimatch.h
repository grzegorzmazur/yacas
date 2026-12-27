#ifndef YACAS_RUBIMATCH_H
#define YACAS_RUBIMATCH_H

/// \file
/// Pattern matching for the Rubi engine (issues #430-#433).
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
/// - Plus and Times are flat and orderless: a pattern h(p1, ..., pk) with
///   h = Plus or Times matches h(e1, ..., en) when the arguments e can be
///   shared out among the p, each p taking at least one and each e going
///   to exactly one p. A p that is Blank() or Blank(h), named or not, can
///   take several arguments and is matched against h of them: a_*u_
///   matches 2*x*y with a = 2, u = x*y.
/// - Optional(p) (Mathematica's p.) and Optional(p, d) (p:d) match what p
///   matches, or can be left out, p then matching the default: d, or 0 as
///   an argument of Plus, 1 as an argument of Times and as the exponent of
///   Power. A sum or product pattern with optional arguments matches
///   anything else as a sum or product of one argument, and x_^m_. matches
///   anything that is not a power as x with m = 1. So (a_. + b_.*x_)^m_.
///   matches x, 3*x and (2 + x)^5. Rubi's rules use x_. in just these three
///   places (40,702 times) and no explicit defaults; elsewhere an Optional
///   is only matched as present.
/// - The last argument of a call (not of Plus or Times) may be a sequence
///   pattern: BlankSequence() (Mathematica's __) or BlankNullSequence()
///   (___), with a head or not, named or not. It takes the arguments left,
///   one or more (none or more), as Sequence(...); the evaluator splices a
///   Sequence into the arguments of a call. Rubi's utility functions use
///   seq__ once, in AbsurdNumberGCD[seq__].
/// - Condition(p, test) matches what p matches when the test, given the
///   bindings so far, holds; the matcher asks the Test it was made with
///   (yacas/rubieval.h supplies one). Without a Test it never matches.
///   Rubi's left-hand sides have no conditions, but patterns in their
///   conditions (MatchQ) do. A condition that fails makes the matcher try
///   the next match, as in Mathematica.
///
/// The matcher works on expressions as they are: canonical form
/// (yacas/rubicanonical.h) is the caller's business, for the pattern as
/// well as for the expression, as in Mathematica, which evaluates the
/// left-hand side of a rule when the rule is defined.
///
/// Matching backtracks: Match with a continuation offers the matches one
/// by one until the continuation accepts one. The order is Mathematica's,
/// as far as it is known: arguments of a call are matched from the left;
/// in Plus and Times the pattern arguments (in canonical order) take their
/// share from the left, each trying single arguments first, in their
/// order, then pairs, triples and so on, and the last one takes the rest.
/// For x_ + y_ against a + b + c that is {a, b+c}, {b, a+c}, {c, a+b},
/// {a+b, c}, {a+c, b}, {b+c, a}, as in the documentation of ReplaceList.
/// An optional argument is tried present before it is left out: a_.*y_
/// against 2*x gives {a, y} = {2, x}, then {x, 2}, then {1, 2*x}, and
/// y_^n_. against x^2 gives {x, 2} before {x^2, 1}.
/// The order decides which match a rule uses when its condition holds for
/// several. Arguments of a call (not Plus or Times) that match in one way
/// only, a plain x_, x_h or x_. or an atom, are matched before the others
/// (#572): that keeps the order of the matches and binds the variables
/// they share with the others, Int[...]'s x_Symbol above all, earlier.
///
/// A Check, if set, is asked after every new binding whether the bindings
/// so far can still lead to an accepted match (the evaluator tests the
/// conjuncts of a rule's condition there, #572); Mark and Restore keep its
/// state in step with backtracking.

#include "lispobject.h"
#include "lispstring.h"

#include <functional>
#include <utility>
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

    /// Decides the test of a Condition pattern, given the bindings so far.
    using Test = std::function<bool(const LispPtr& test, const Bindings&)>;

    /// Asked after each new binding; false rejects the bindings so far.
    struct Check {
        virtual ~Check() = default;
        virtual bool Bound(const Bindings& b) = 0;
        virtual std::size_t Mark() const = 0;
        virtual void Restore(std::size_t mark) = 0;
    };

    explicit RubiMatcher(LispEnvironment& env, Test test = nullptr, Check* check = nullptr);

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
    bool matchArguments(const LispPtr& p, const LispPtr& e, const Next& k);
    bool matchDefault(const LispPtr& p, const LispPtr& d, const Next& k);
    bool matchSequence(const std::vector<LispPtr>& ps, const std::vector<LispPtr>& es, std::size_t i, const Next& k);
    bool matchOrderless(const LispString* h, const std::vector<LispPtr>& ps, const std::vector<LispPtr>& es,
                        const Next& k);
    bool share(const LispString* h, const std::vector<LispPtr>& ps, std::size_t i, const std::vector<LispPtr>& es,
               std::vector<bool>& used, const Next& k);
    bool canTakeSeveral(const LispString* h, const LispPtr& p) const;
    bool matchesCallOf(const LispString* h, const LispPtr& p) const;
    std::pair<std::size_t, std::size_t> shareSizes(const LispString* h, const std::vector<LispPtr>& ps, std::size_t i,
                                                   std::size_t n, std::size_t needed) const;
    bool matchShare(const LispString* h, const LispPtr& p, const std::vector<LispPtr>& es, const std::vector<std::size_t>& left,
                    const std::vector<std::size_t>& pick, std::vector<bool>& used, const Next& k);
    bool matchesOnce(const LispPtr& p) const;
    bool isOptional(const LispPtr& p) const;
    std::size_t sequenceMinimum(const LispPtr& p) const;
    std::size_t required(const std::vector<LispPtr>& ps, std::size_t i) const;
    bool mayMatchOtherHeads(const LispPtr& p) const;
    bool mayMatch(const LispPtr& p, const LispPtr& e) const;
    LispPtr call(const LispString* h, const std::vector<LispPtr>& as);

    bool hasHead(const LispPtr& e, const LispPtr& h) const;
    bool isAtomicNumber(const LispPtr& e) const;
    bool isNumberAtom(const LispPtr& e) const;
    const LispPtr* bound(const LispString* name) const;

    LispEnvironment& env_;
    Test test_;
    Check* check_;
    const LispString* Pattern_;
    const LispString* Plus_;
    const LispString* Times_;
    const LispString* Blank_;
    const LispString* Optional_;
    const LispString* BlankSequence_;
    const LispString* BlankNullSequence_;
    const LispString* Sequence_;
    const LispString* Power_;
    const LispString* Condition_;
    const LispString* Rational_;
    const LispString* Complex_;
    const LispString* Integer_;
    const LispString* Real_;
    const LispString* String_;
    const LispString* Symbol_;
    LispPtr zero_;
    LispPtr one_;
    Bindings bindings_;
};

/// Structural equality of engine expressions (Mathematica's SameQ).
bool RubiSame(const LispPtr& a, const LispPtr& b);

#endif
