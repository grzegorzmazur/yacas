#ifndef YACAS_RUBIPOLYNOMIAL_H
#define YACAS_RUBIPOLYNOMIAL_H

/// \file
/// Mathematica's polynomial built-in functions for the Rubi engine (issues
/// #486 and #440). They work on the engine's canonical form
/// (yacas/rubicanonical.h); coefficients can be any expressions free of the
/// variable.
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
///   powers too, with the numerator expanded, and cancels the polynomial
///   GCD of numerator and denominator; when there is one, the denominator
///   comes out expanded too.
/// - The GCD functions see an expression as a polynomial with integer
///   coefficients in its kernels: what is not a sum, a product, a positive
///   integer power or an exact number (x, Sqrt(a), Sin(x), x^n). Kernels
///   are independent variables, I too (Complex(a, b) is a + b I), so a
///   common factor over the Gaussian rationals is missed (yacas/rubimpoly.h
///   has the algorithms).
///   - PolynomialGCD(p1, p2, ...): the GCD, with a positive leading
///     coefficient in the kernel that comes last in canonical order.
///   - Cancel(u): in each term of a sum, numerator and denominator divided
///     by their GCD; u as it is when there is none.
///   - Discriminant(u, x): for a + b x + c x^2, b^2 - 4 a c; in general the
///     resultant of u and its derivative over the leading coefficient.
///   - Factor(u): over a common denominator, the square-free factors of
///     numerator and denominator, and those in one variable split into
///     their irreducible factors over the rationals (#530); Mathematica
///     factors polynomials in several variables completely too. u as it is
///     when nothing factors.
///   - FactorSquareFree(u), FactorSquareFreeList(u): the square-free factors
///     ({{unit, 1}, {factor, power}, ...} for the list).
/// - PolynomialQuotient, PolynomialRemainder and
///   PolynomialQuotientRemainder(u, v, x): long division in x.
/// - Apart(u, x): partial fractions, when the denominator is a product of
///   powers of linear factors in x (#437), or of factors of any degree in x
///   that are coprime, split further where Factor finds factors (#507);
///   Apart(u) in the one variable every factor of the denominator has.
///   Otherwise u as it is.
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

/// Forget the results remembered (of Simplify and Together): they may not
/// hold once rules change.
void RubiForgetRemembered(LispEnvironment& aEnvironment);

#endif
