#ifndef YACAS_RUBINUMERIC_H
#define YACAS_RUBINUMERIC_H

/// \file
/// Numeric evaluation of engine-form expressions (yacas/rubiform.h) for the
/// Rubi engine's zero test, comparisons and N (issue #436).
///
/// Values are complex, in long double. Along with a value the evaluation
/// keeps a bound on its rounding error, so that a small value can be told
/// from a cancellation: a sum whose terms are 1e10 and whose value is 1e-9
/// is zero to working precision, one whose terms are 1 is not.
///
/// Numbers, Rational and Complex have their values; Pi, E, gamma (Euler's
/// constant), Catalan, GoldenRatio and Degree theirs. Plus, Times, Power,
/// Ln, the trigonometric and hyperbolic functions and their inverses
/// (Rubi's inert sin, cos, ... too), Abs, Re, Im, Conjugate and Sqrt are
/// evaluated on principal branches, as Mathematica's are, with its values
/// on the branch cuts (issue #447): ArcSin[2] the limit from below,
/// Log[-2] the one from above. Together,
/// Simplify, FullSimplify, Expand, Factor, Cancel, Refine and Quiet don't
/// change a value. Other symbols get values from a point (when there is
/// one), and so do calls of other functions: a generic value for each
/// distinct call, which makes the result "opaque": f(a) - f(a) is zero, but
/// f(a) - g(a) may be zero for all the evaluation knows.

#include "lispobject.h"

#include <complex>
#include <optional>

class LispEnvironment;

struct RubiNumber {
    std::complex<long double> value;
    long double error;   // the rounding error is at most about error * epsilon
    bool opaque = false; // it depends on values of unknown functions
    bool symbolic = false; // it depends on values of symbols
};

/// The value of e, symbols and unknown calls getting values from point k
/// (k < 0: none, so that only numeric expressions have values).
std::optional<RubiNumber> RubiNumeric(LispEnvironment& aEnvironment, const LispPtr& e, int k);

enum class RubiZero { Yes, No, Unknown };

/// Whether e is zero: numerically, at several points (as Mathematica's
/// PossibleZeroQ), complex ones and, before saying Yes, real ones of either
/// sign, where branch cuts of logarithms and roots may make it nonzero.
/// Unknown when no evaluation decides, e.g. when e contains a function the
/// evaluation doesn't know.
RubiZero RubiPossibleZero(LispEnvironment& aEnvironment, const LispPtr& e);

/// Whether a value is zero, nonzero, or too close to tell.
RubiZero RubiZeroValue(const RubiNumber& n);

#endif
