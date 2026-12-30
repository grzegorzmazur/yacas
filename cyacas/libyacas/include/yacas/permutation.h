// Permutations of positive integers, for Cycles and the functions on it
// (scripts/permutations.rep).

#ifndef YACAS_PERMUTATION_H
#define YACAS_PERMUTATION_H

#include "yacas/mp/zz.hpp"

#include <cstdint>
#include <vector>

namespace yacas {

    /// A permutation of the positive integers which moves finitely many.
    ///
    /// It is kept as disjoint cycles in normal form: no cycles of one point,
    /// the smallest point first in each cycle, the cycles ordered by their
    /// first points. So equal permutations have equal cycles, and the size
    /// depends only on the number of points moved, not on how large they are.
    class Permutation {
    public:
        using Point = std::uint32_t;
        using Points = std::vector<Point>;

        /// the identity
        Permutation() = default;

        /// from disjoint cycles in any form; throws std::invalid_argument if
        /// a point is 0 or occurs twice
        static Permutation from_cycles(std::vector<Points> cycles);

        /// from the images of 1, 2, ..., n; throws std::invalid_argument if
        /// they aren't 1, 2, ..., n in some order
        static Permutation from_images(const Points& images);

        /// the product, the first factor applied first
        static Permutation product(const std::vector<Permutation>& factors);

        const std::vector<Points>& cycles() const { return _cycles; }

        Permutation inverse() const;
        Permutation power(const mp::ZZ& n) const;

        /// the least n > 0 for which the n-th power is the identity
        mp::ZZ order() const;

        /// 1 for an even permutation, -1 for an odd one
        int sign() const;

        /// the points moved, in ascending order
        Points support() const;

        /// the largest point moved, 0 for the identity
        Point largest() const;

        Point image(Point point) const;

        bool operator==(const Permutation&) const = default;

    private:
        /// brings disjoint cycles to normal form
        explicit Permutation(std::vector<Points> cycles);

        std::vector<Points> _cycles;
    };
}

#endif
