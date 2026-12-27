#ifndef YACAS_RUBIFORM_H
#define YACAS_RUBIFORM_H

/// \file
/// The expression form of the Rubi integration engine (issue #428), and
/// conversion between it and ordinary yacas expressions.
///
/// The engine form is an ordinary yacas expression tree in the shape
/// Mathematica gives expressions, which is the shape Rubi's rules expect:
///
/// - Plus(a, b, ...) and Times(a, b, ...) are n-ary and never contain
///   themselves as direct arguments: a-b is Plus(a, Times(-1, b)) and a/b
///   is Times(a, Power(b, -1));
/// - Power(b, e); Sqrt(u) is Power(u, Rational(1, 2)) and Exp(u) is
///   Power(E, u), with the atom E for Euler's number;
/// - numbers are integers, floats, Rational(p, q) with q > 1 and
///   gcd(p, q) = 1, and Complex(re, im) with numeric parts (I is
///   Complex(0, 1));
/// - yacas's Deriv(x, n) f(x) is Derivative(n, f, x), n! is Factorial(n);
/// - every other function keeps its yacas name and is inert to the
///   engine (Sec, Csc and Cot are not turned into 1/Cos etc.);
/// - a variable named E is renamed to Rubi'Var'E, since E means Euler's
///   number in the engine.
///
/// Arithmetic is not evaluated beyond what the shape needs (division by
/// an integer gives a Rational, 1/(x^n) gives Power(x, -n)); folding numbers
/// and sorting arguments is the canonical evaluator's job (issue #429).
///
/// FromRubiForm turns an engine expression back into one written with
/// yacas's operators; ToRubiForm(FromRubiForm(e)) gives e back for every e
/// that ToRubiForm produced.

#include "lispobject.h"

class LispEnvironment;

void ToRubiForm(LispEnvironment& aEnvironment, LispPtr& aResult, const LispPtr& aExpression);
void FromRubiForm(LispEnvironment& aEnvironment, LispPtr& aResult, const LispPtr& aExpression);

#endif
