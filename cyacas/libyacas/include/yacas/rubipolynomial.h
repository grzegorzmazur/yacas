#ifndef YACAS_RUBIPOLYNOMIAL_H
#define YACAS_RUBIPOLYNOMIAL_H

/// \file
/// Mathematica's polynomial built-in functions for the Rubi engine, those
/// that need no polynomial GCD (issue #486). They work on the engine's
/// canonical form (yacas/rubicanonical.h); coefficients can be any
/// expressions free of the variable.
///
/// A variable form is x or x^n: x^(k*n) then counts as form^k.
/// - Expand(u) multiplies out products and positive integer powers of sums,
///   not inside functions and not in denominators; Expand(u, x) leaves the
///   sums free of x as they are. Distribute(u, Plus, Times) multiplies out
///   the top level only.
/// - Coefficient(u, form, n) (n defaults to 1), CoefficientList(u, form),
///   Exponent(u, form) and Exponent(u, form, h), h Max, Min, List or another
///   function of the exponents, all work on Expand(u, x): a term c*form^k
///   has coefficient c (which may depend on x otherwise: Sin(x), 1/(1+x)) and
///   exponent k. Exponent(0, x) is -Infinity.
/// - PolynomialQ(u, form) looks at u as it is, without expanding; form can
///   be a list.
/// - Numerator(u) and Denominator(u) split a product by the sign of the
///   exponents (and rational numbers); a sum is a numerator.
/// - Together(u) brings sums over a common denominator, inside products and
///   powers too, with the numerator expanded. It cancels only what is the
///   same on both sides; Mathematica also cancels polynomial GCDs (#440).
/// - PolynomialQuotient, PolynomialRemainder and
///   PolynomialQuotientRemainder(u, v, x): long division in x.
/// - Apart(u, x): partial fractions, when the denominator is a product of
///   powers of linear factors in x (#437); Apart(u) in the one variable
///   every factor of the denominator has. Otherwise u as it is.
/// - Simplify(u) and FullSimplify(u): the smallest of u, Expand(u) and
///   Together(u) by leaf count, a start on Mathematica's (#441).

#include "lispobject.h"

#include <optional>
#include <string>
#include <vector>

class LispEnvironment;
class RubiEvaluator;

/// The value of f(args), the arguments evaluated, when f is one of these
/// functions and it evaluates.
std::optional<LispPtr> RubiPolynomial(LispEnvironment& aEnvironment, RubiEvaluator& aEvaluator, const std::string& f,
                                      const std::vector<LispPtr>& args);

#endif
