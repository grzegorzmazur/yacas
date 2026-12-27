#ifndef YACAS_RUBIMPOLY_H
#define YACAS_RUBIMPOLY_H

/// \file
/// Multivariate polynomials with integer coefficients, for the Rubi
/// engine's GCD-based built-ins (Together, Cancel, PolynomialGCD; issue
/// #440). Nothing here knows about expressions: yacas/rubipolynomial.h turns
/// expressions into these polynomials and back.
///
/// A polynomial has a fixed number of variables, numbered from 0. Its terms
/// are kept in lexicographic order of the exponent vectors, variable 0 the
/// most significant. Variable 0 is the main variable of gcd's recursion.

#include "yacas/mp/zz.hpp"

#include <map>
#include <optional>
#include <vector>

class RubiPoly {
public:
    using ZZ = yacas::mp::ZZ;
    using Monomial = std::vector<unsigned>;

    explicit RubiPoly(std::size_t variables = 0) : n_(variables) {}

    static RubiPoly constant(std::size_t variables, const ZZ& c);
    /// the variable v, to the power k
    static RubiPoly variable(std::size_t variables, std::size_t v, unsigned k = 1);

    std::size_t variables() const { return n_; }
    const std::map<Monomial, ZZ>& terms() const { return terms_; }
    bool isZero() const { return terms_.empty(); }
    /// a constant (no variable), or zero
    bool isConstant() const;
    /// the constant term
    ZZ constantTerm() const;
    bool operator==(const RubiPoly& p) const { return terms_ == p.terms_; }

    RubiPoly operator+(const RubiPoly& p) const;
    RubiPoly operator-(const RubiPoly& p) const;
    RubiPoly operator-() const;
    RubiPoly operator*(const RubiPoly& p) const;
    RubiPoly operator*(const ZZ& c) const;
    RubiPoly pow(unsigned k) const;

    /// the quotient when p divides this exactly
    std::optional<RubiPoly> divide(const RubiPoly& p) const;
    /// the quotient when every coefficient is a multiple of c
    std::optional<RubiPoly> divide(const ZZ& c) const;

    /// the degree in v (-1 for zero)
    int degree(std::size_t v) const;
    /// whether v occurs
    bool has(std::size_t v) const { return degree(v) > 0; }
    /// the coefficients in v, by power: free of v
    std::vector<RubiPoly> coefficients(std::size_t v) const;
    /// the gcd of the coefficients, positive (zero for zero)
    ZZ content() const;
    /// the coefficient of the term first in lexicographic order
    ZZ leadingCoefficient() const;

    /// the greatest common divisor, with a positive leading coefficient
    static RubiPoly gcd(const RubiPoly& a, const RubiPoly& b);

    /// the discriminant in v: for a + b v + c v^2, b^2 - 4 a c
    std::optional<RubiPoly> discriminant(std::size_t v) const;

    /// the derivative in v
    RubiPoly derivative(std::size_t v) const;

    /// A factorization: this is unit times the product of the factors to
    /// their powers; unit is +-1 times the integer content, the factors
    /// have positive leading coefficients.
    struct Factors {
        ZZ unit;
        std::vector<std::pair<RubiPoly, unsigned>> factors;
    };
    /// square-free factors (Yun's algorithm, in each variable in turn),
    /// each power of a variable on its own
    Factors squareFree() const;
    /// squareFree, the factors of one variable split further into their
    /// irreducible factors over the rationals (Zassenhaus; #530)
    Factors factor() const;

private:
    std::size_t n_;
    std::map<Monomial, ZZ> terms_;

    void add(const Monomial& m, const ZZ& c);
    static RubiPoly fromCoefficients(std::size_t variables, std::size_t v, const std::vector<RubiPoly>& cs);
    static RubiPoly gcdIn(const RubiPoly& a, const RubiPoly& b, std::size_t v);
    static bool coprimeIn(const RubiPoly& a, const RubiPoly& b, std::size_t v);
    static RubiPoly primitiveGcd(RubiPoly a, RubiPoly b, std::size_t v);
    static RubiPoly pseudoRemainder(const RubiPoly& a, const RubiPoly& b, std::size_t v);
    static RubiPoly resultant(const RubiPoly& a, const RubiPoly& b, std::size_t v);
    RubiPoly contentIn(std::size_t v) const;
    RubiPoly normalized() const;
    void squareFreeInto(std::vector<std::pair<RubiPoly, unsigned>>& out, unsigned power) const;
    std::vector<RubiPoly> linearFactors(std::size_t v) const;
    std::vector<RubiPoly> univariateFactors(std::size_t v) const;
};

#endif
