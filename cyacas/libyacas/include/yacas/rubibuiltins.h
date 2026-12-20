#ifndef YACAS_RUBIBUILTINS_H
#define YACAS_RUBIBUILTINS_H

/// \file
/// Mathematica's built-in functions that Rubi's rules and utility functions
/// call, for the Rubi engine (issue #436). The evaluator (yacas/rubieval.h)
/// tries them after evaluating a call's arguments and before the rules.
/// A built-in that can't decide - say x > 1 for a symbol x - leaves the call
/// as it is, as Mathematica does.
///
/// - PossibleZeroQ(u): exact numbers exactly; otherwise numerically at
///   several points (yacas/rubinumeric.h), and when that can't decide,
///   yacas's Simplify(u) = 0.
/// - Equal, Unequal, Greater, Less, GreaterEqual, LessEqual: exact numbers
///   exactly, numeric expressions (Sqrt(2), Pi) numerically; Equal(u, u)
///   is True. With several arguments, Equal and the comparisons hold for
///   each argument and the next, Unequal for any two.
/// - IntegerQ, NumberQ, NumericQ, EvenQ, OddQ, Head, N, Re, Im, Abs,
///   Conjugate (of numbers), First, Rest, Last, Most, Length, Part, FreeQ
///   (form an expression or a pattern; heads count), Quiet, Refine (the
///   expression, assumptions aside).
///
/// The polynomial functions are in yacas/rubipolynomial.h.
///
/// Some of Rubi's own utility functions are here too, where Rubi's
/// definitions use what the engine doesn't have (sequence patterns, Scan):
/// IntegersQ, FractionQ, RationalQ, HalfIntegerQ.

#include "lispobject.h"

#include <optional>
#include <vector>

class LispEnvironment;
class LispString;
class RubiEvaluator;

/// The value of the call f(args) (arguments evaluated), when f is a
/// built-in and it evaluates.
std::optional<LispPtr> RubiBuiltin(LispEnvironment& aEnvironment, RubiEvaluator& aEvaluator, const LispString* f,
                                   const std::vector<LispPtr>& args);

#endif
