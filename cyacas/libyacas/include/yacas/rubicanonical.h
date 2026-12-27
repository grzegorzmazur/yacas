#ifndef YACAS_RUBICANONICAL_H
#define YACAS_RUBICANONICAL_H

/// \file
/// The canonical evaluator of the Rubi integration engine (issue #429).
///
/// Rubi's rules are written for Mathematica, which brings every expression
/// to a canonical form before a rule sees it. RubiCanonical does the same
/// for Plus, Times and Power on the engine form (yacas/rubiform.h). It
/// works bottom up; every other function is inert, with its arguments
/// brought to canonical form.
///
/// Numbers
/// - integers, Rational(p, q) and Complex(re, im) are exact; arithmetic on
///   them is exact, and Rational(2, 4) is Rational(1, 2), Complex(1, 0) is 1;
/// - a float makes the result of + and * inexact; a float raised to an
///   integer is computed, a float raised to anything else, or any number
///   raised to a float, is left alone (Mathematica would evaluate it);
/// - 0^(-n) and 0^0 are left alone (Mathematica: ComplexInfinity and
///   Indeterminate).
///
/// Plus
/// - nested sums are flattened and the numbers are added up;
/// - like terms are collected: 2*x + 3*x is 5*x, x - x is 0. Terms are
///   alike when they are equal apart from a leading number, so Sqrt(2)*x
///   and x are not;
/// - an exact 0 is dropped, an inexact one is kept;
/// - the terms are sorted (see Order below).
///
/// Times
/// - nested products are flattened and the numbers are multiplied; an exact
///   0 makes the product 0;
/// - factors with the same base are combined by adding exponents: x*x is
///   x^2, x^a*x^b is x^(a+b), Sqrt(x)*Sqrt(x) is x, E*E^x is E^(1+x);
/// - powers of positive rationals with fractional exponents (radicals) are
///   brought to one form together with the rational coefficient: every
///   prime they share gets a single exponent, split into an integer part
///   (into the coefficient) and a fractional part between -1 and 1, and
///   primes with the same fractional exponent share one base, a rational
///   one when the exponent has both signs: 2*Sqrt(2) stays,
///   Sqrt(2)/2 is 1/Sqrt(2), Sqrt(6)/2 is Sqrt(3/2), Sqrt(2)*Sqrt(3) is
///   Sqrt(6), 2^(1/3)*3^(2/3) stays. A pure imaginary coefficient takes
///   part with its rational factor; other complex and inexact coefficients
///   do not;
/// - a rational coefficient is taken into powers of integers with symbolic
///   exponents: 2*2^x is 2^(1+x), 20*2^x*5^x is 2^(2+x)*5^(1+x), 2^x/4 is
///   2^(-2+x);
/// - -1*(a + b) is -a - b; other numbers are not distributed over sums;
/// - the trig functions of one argument with integer exponents, taken
///   together as Sin^a*Cos^b, are written with Tan, Cot, Sec and Csc
///   wherever Mathematica writes them so (#562): Sin/Cos is Tan,
///   Sin^2/Cos^3 is Sec*Tan^2, Cos/Sin^2 is Cot*Csc, Tan*Cos is Sin,
///   Sin*Csc is 1, 1/(Sin*Cos) is Csc*Sec; likewise Sinh ... Csch.
///   Other exponents stay: Sqrt(Sin(x))/Cos(x) is Sec(x)*Sqrt(Sin(x));
/// - the factors are sorted, the number first.
///
/// Power
/// - x^0 is 1, x^1 is x, 1^x is 1, 0^r is 0 for a positive number r;
/// - a trig function raised to a negative integer is its reciprocal raised
///   to the opposite: Sin(x)^-2 is Csc(x)^2, 1/Tan(x) is Cot(x) (#562);
/// - a number raised to an integer is computed exactly (powers of I
///   included: I^2 is -1, I^-1 is -I);
/// - rationals raised to fractions are brought to the radical form above:
///   12^(1/2) is 2*3^(1/2), 8^(1/3) is 2, 2^(5/2) is 4*2^(1/2),
///   2^(-5/2) is 2^(-1/2)/4, (1/2)^(1/2) is 2^(-1/2), (1/2)^x is 2^(-x).
///   Radicands are factored by trial division by the primes below 1000;
///   what is left after that is treated as a prime, after taking out
///   perfect powers;
/// - negative rationals: (-1)^r is reduced to an exponent between 0 and 1,
///   with a sign in front ((-1)^(4/3) is -(-1)^(1/3)), and (-1)^(1/2) is I;
///   for square roots (-a)^(p/2) is I^p*a^(p/2), so Sqrt(-8) is 2*I*Sqrt(2);
///   other roots take out perfect powers and keep the sign under the root:
///   (-8)^(1/3) is 2*(-1)^(1/3), (-16)^(1/3) is 2*(-2)^(1/3), (-2)^(1/3)
///   stays;
/// - I^r and (-I)^r for a fraction r are (-1)^(r/2) and (-1)^(-r/2);
/// - E^(I*Pi*n/2) is I^n for an integer n: E^(I*Pi) is -1, E^(-I*Pi/2)
///   is -I (#568); other multiples of Pi and sums in the exponent stay;
/// - (x^a)^n is x^(a*n) when n is an integer, or when a is a real number
///   with -1 < a <= 1: (x^2)^(1/2) and (1/x)^(1/2) stay;
/// - (a*b)^n is a^n*b^n when n is an integer; for other exponents only
///   exact positive numbers come out: Sqrt(4*x) is 2*Sqrt(x), Sqrt(-2*x) is
///   Sqrt(2)*Sqrt(-x), Sqrt(I*x) stays.
///
/// Order
///
/// The canonical order is Mathematica's Order as far as it is known; the
/// sums and products in the optimal antiderivatives of Rubi's test suite,
/// which Mathematica printed in its order, agree with it in 99.9% of the
/// neighbouring terms and 99.99% of the neighbouring factors (checked with
/// utils/rubi/check_canonical.py).
/// - numbers first, by real part, then by the size of the imaginary part;
///   an exact number before an inexact one of the same value;
/// - then strings, then symbols, by name, ignoring case first and putting
///   a lower case letter before its upper case one (a < A < b);
/// - products compare as lists of their factors without the numeric
///   coefficient, from the last factor back, a shorter list first when one
///   ends the other; the coefficients break ties. Anything that is not a
///   product compares like a product of itself. So x < x*y, x^2 < x*y,
///   x*y < y^2, 2*Cos(x) < Sin(x);
/// - sums compare the same way, term by term from the last, without their
///   number term, which breaks ties (no number counts as 0): x < 1 + x,
///   -1 + x < x;
/// - powers compare by base, then by exponent, and anything else is its own
///   base with exponent 1: x < x^2, x^2 < y, Sqrt(x) < x;
/// - other expressions come after symbols and compare by head, then a call
///   with fewer arguments first, then argument by argument from the left:
///   EllipticF(u, m) < Sec(x). Derivative(n, f, x) has Mathematica's head
///   Derivative[n][f], which comes after every symbol.
///
/// Not done (Mathematica does): combining radicals with I or with (-1)^r
/// (I*(-1)^(1/3) is (-1)^(5/6)), and numeric evaluation of exact radicals
/// multiplied by floats.

#include "lispobject.h"

#include <vector>

class LispEnvironment;

/// Bring an engine expression to canonical form.
void RubiCanonical(LispEnvironment& aEnvironment, LispPtr& aResult, const LispPtr& aExpression);

/// aHead(aArguments) in canonical form, the arguments in canonical form
/// already: only the call itself is brought to it.
void RubiCanonicalCall(LispEnvironment& aEnvironment, LispPtr& aResult, const LispString* aHead, const std::vector<LispPtr>& aArguments);

/// The canonical order of two canonical engine expressions: -1, 0 or 1.
int RubiOrder(LispEnvironment& aEnvironment, const LispPtr& a, const LispPtr& b);

#endif
