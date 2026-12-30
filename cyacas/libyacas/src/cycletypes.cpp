#include "yacas/cycletypes.h"

#include "yacas/stabilizerchain.h"

#include <algorithm>
#include <array>
#include <cstdint>
#include <format>
#include <optional>
#include <stdexcept>
#include <utility>

namespace yacas {

    namespace {
        using Checkpoint = PermutationGroup::Checkpoint;
        using Images = StabilizerChain::Images;
        using Point = Permutation::Point;
        using mp::ZZ;

        void check_number_of_types(std::size_t n,
                                   const CycleTypesLimits& limits)
        {
            if (n > limits.types)
                throw std::length_error(std::format(
                    "the elements of the group have more than {} cycle types",
                    limits.types));
        }

        CycleType to_type(const std::map<std::size_t, std::size_t>& numbers)
        {
            CycleType type;
            for (const auto& [length, number] : numbers)
                if (number > 0)
                    type.push_back({length, number});
            return type;
        }

        // the type of p on n points
        CycleType type_of(const Permutation& p, std::size_t n)
        {
            std::map<std::size_t, std::size_t> numbers{{1, n}};
            for (const Permutation::Points& c : p.cycles()) {
                numbers[1] -= c.size();
                ++numbers[c.size()];
            }
            return to_type(numbers);
        }

        // the type of the k-th power of a permutation of this type
        CycleType type_of_power(const CycleType& type, const ZZ& k)
        {
            std::map<std::size_t, std::size_t> numbers;
            for (const auto& [length, number] : type) {
                // the cycle falls apart into this many shorter ones
                const ZZ parts = gcd(ZZ(length), k);
                ZZ shorter(length);
                shorter /= parts;
                numbers[shorter.to<std::size_t>()] +=
                    parts.to<std::size_t>() * number;
            }
            return to_type(numbers);
        }

        // the type of two permutations which move different points
        CycleType together(const CycleType& a, const CycleType& b)
        {
            std::map<std::size_t, std::size_t> numbers;
            for (const CycleType* type : {&a, &b})
                for (const auto& [length, number] : *type)
                    numbers[length] += number;
            return to_type(numbers);
        }

        // the primes which divide the lengths of the cycles, with the highest
        // powers of them that do
        std::map<std::size_t, unsigned> prime_powers(const CycleType& type)
        {
            std::map<std::size_t, unsigned> powers;
            const auto add = [&powers](std::size_t prime, unsigned exponent) {
                powers[prime] = std::max(powers[prime], exponent);
            };
            for (const CycleCount& c : type) {
                std::size_t rest = c.length;
                for (std::size_t p = 2; p * p <= rest; ++p) {
                    unsigned exponent = 0;
                    while (rest % p == 0) {
                        rest /= p;
                        ++exponent;
                    }
                    if (exponent > 0)
                        add(p, exponent);
                }
                if (rest > 1)
                    add(rest, 1);
            }
            return powers;
        }

        // The powers of p. Those of the same order have the same type.
        CycleTypes cyclic_types(const Permutation& p,
                                std::size_t n,
                                const CycleTypesLimits& limits)
        {
            const CycleType type = type_of(p, n);

            // the orders of the powers, which are the divisors of the order of
            // p, and how many powers have this order
            std::vector<std::pair<ZZ, ZZ>> orders{{ZZ(1), ZZ(1)}};
            for (const auto& [prime, exponent] : prime_powers(type)) {
                const std::size_t size = orders.size();
                check_number_of_types(size * (exponent + 1), limits);
                for (std::size_t i = 0; i < size; ++i) {
                    auto [order, powers] = orders[i];
                    for (unsigned j = 0; j < exponent; ++j) {
                        order *= ZZ(prime);
                        powers *= ZZ(j == 0 ? prime - 1 : prime);
                        orders.emplace_back(order, powers);
                    }
                }
            }

            CycleTypes types;
            const ZZ whole = p.order();
            for (const auto& [order, powers] : orders) {
                ZZ k(whole);
                k /= order;
                types[type_of_power(type, k)] += powers;
            }
            return types;
        }

        // Nothing if there is no r and s of order 2 with s r s = 1 / r among
        // some simple products of the generators p and q. Otherwise the
        // elements are the powers r^k and the s r^k, and r changes an s r^k to
        // s r^(k+2).
        std::optional<CycleTypes> dihedral_types(const Permutation& p,
                                                 const Permutation& q,
                                                 std::size_t n,
                                                 const CycleTypesLimits& limits)
        {
            using Pair = std::pair<Permutation, Permutation>;
            const std::array<Pair, 3> pairs{
                Pair{p, q}, Pair{q, p}, Pair{Permutation::product({p, q}), p}};
            for (const auto& [r, s] : pairs) {
                const ZZ order = r.order();
                // if r = 1 / r, s could be a power of r
                if (order <= ZZ(2) || s.order() != 2 ||
                    Permutation::product({s, r, s}) != r.inverse())
                    continue;

                CycleTypes types = cyclic_types(r, n, limits);
                ZZ half(order);
                half /= 2;
                ZZ other(order);
                other -= half;
                types[type_of(s, n)] += half;
                types[type_of(Permutation::product({s, r}), n)] += other;
                return types;
            }
            return std::nullopt;
        }

        // all, or all even, permutations of n points: one type for each way to
        // write n as a sum
        class AllTypes {
        public:
            AllTypes(std::size_t n, bool odd, const CycleTypesLimits& limits) :
                _n(n), _odd(odd), _limits(limits)
            {
                for (std::size_t i = 1; i <= n; ++i) {
                    _factorials.push_back(_factorials.back());
                    _factorials.back() *= ZZ(i);
                }
            }

            CycleTypes find()
            {
                add(1, _n);
                return std::move(_types);
            }

        private:
            // the types which start with _type, go on with cycles of this and
            // larger lengths, and have the given number of points left
            void add(std::size_t length, std::size_t left)
            {
                if (left == 0) {
                    add_type();
                    return;
                }
                for (; length <= left; ++length) {
                    // after this length there has to be room for a longer one
                    for (std::size_t i = left / length; i > 0; --i) {
                        const std::size_t rest = left - i * length;
                        if (rest != 0 && rest <= length)
                            continue;
                        _type.push_back({length, i});
                        add(length + 1, rest);
                        _type.pop_back();
                    }
                }
            }

            void add_type()
            {
                std::size_t transpositions = 0;
                for (const auto& [length, number] : _type)
                    transpositions += (length - 1) * number;
                if (transpositions % 2 != 0 && !_odd)
                    return;

                // the cycles of each length can be exchanged, and each of them
                // can start with any of its points
                ZZ same(1);
                for (const auto& [length, number] : _type) {
                    ZZ starts(length);
                    starts.pow(static_cast<unsigned>(number));
                    same *= starts;
                    same *= _factorials[number];
                }
                ZZ elements(_factorials[_n]);
                elements /= same;
                _types.try_emplace(_type, std::move(elements));
                check_number_of_types(_types.size(), _limits);
            }

            std::size_t _n;
            bool _odd;
            CycleTypesLimits _limits;
            // of 0, 1, ..., n
            std::vector<ZZ> _factorials{ZZ(1)};
            CycleType _type;
            CycleTypes _types;
        };

        // finds the types of permutations given by their images
        class TypeCounter {
        public:
            explicit TypeCounter(std::size_t n) : _seen(n), _numbers(n + 1) {}

            void add(const Images& p)
            {
                std::ranges::fill(_seen, char(0));
                std::ranges::fill(_numbers, 0);
                for (std::size_t i = 0; i < p.size(); ++i) {
                    std::size_t length = 0;
                    for (std::size_t j = i; !_seen[j]; j = p[j]) {
                        _seen[j] = 1;
                        ++length;
                    }
                    ++_numbers[length];
                }
                _type.clear();
                for (std::size_t i = 1; i < _numbers.size(); ++i)
                    if (_numbers[i] > 0)
                        _type.push_back({i, _numbers[i]});
                ++_elements[_type];
            }

            CycleTypes types() const
            {
                CycleTypes r;
                for (const auto& [type, number] : _elements)
                    r.try_emplace(type, number);
                return r;
            }

        private:
            std::vector<char> _seen;
            std::vector<std::uint32_t> _numbers;
            CycleType _type;
            std::map<CycleType, std::uint64_t> _elements;
        };

        // generators which can't be separated by the points they move
        CycleTypes connected_types(const std::vector<Permutation>& generators,
                                   const CycleTypesLimits& limits,
                                   const Checkpoint& checkpoint)
        {
            const MovedPoints points(generators);
            const std::size_t n = points.size();

            if (generators.size() == 1)
                return cyclic_types(generators[0], n, limits);
            if (generators.size() == 2)
                if (auto types =
                        dihedral_types(generators[0], generators[1], n, limits))
                    return std::move(*types);

            const PermutationGroup group(generators, checkpoint);
            const ZZ order = group.order();
            ZZ all(1);
            for (std::size_t i = 2; i <= n; ++i)
                all *= ZZ(i);
            if (order == all)
                return AllTypes(n, true, limits).find();
            // no other group has half of the permutations
            all /= 2;
            if (order == all)
                return AllTypes(n, false, limits).find();

            if (order > ZZ(limits.elements))
                throw std::length_error(std::format(
                    "{} elements of the group would have to be looked at one "
                    "by one, which is more than {}",
                    order.to_string(),
                    limits.elements));
            TypeCounter counter(n);
            std::size_t done = 0;
            group.for_each([&counter, &done, &checkpoint](const Images& p) {
                if (++done % 1024 == 0)
                    checkpoint();
                counter.add(p);
            });
            CycleTypes types = counter.types();
            check_number_of_types(types.size(), limits);
            return types;
        }

        // Divides the generators into sets which move different points. The
        // group is the direct product of the groups generated by the sets.
        std::vector<std::vector<Permutation>>
        connected_sets(const std::vector<Permutation>& generators)
        {
            struct Set {
                Permutation::Points points;
                std::vector<Permutation> generators;
            };
            std::vector<Set> sets;
            for (const Permutation& p : generators) {
                const Permutation::Points support = p.support();
                if (support.empty())
                    continue;
                Set united{support, {}};
                std::erase_if(sets, [&support, &united](const Set& set) {
                    if (std::ranges::none_of(support, [&set](Point x) {
                            return std::ranges::binary_search(set.points, x);
                        }))
                        return false;
                    united.points.insert(united.points.end(),
                                         set.points.begin(),
                                         set.points.end());
                    united.generators.insert(united.generators.end(),
                                             set.generators.begin(),
                                             set.generators.end());
                    return true;
                });
                united.generators.push_back(p);
                std::ranges::sort(united.points);
                const auto [first, last] = std::ranges::unique(united.points);
                united.points.erase(first, last);
                sets.push_back(std::move(united));
            }

            std::vector<std::vector<Permutation>> r;
            for (Set& set : sets)
                r.push_back(std::move(set.generators));
            return r;
        }
    }

    CycleType with_fixed_points(const CycleType& type, std::size_t n)
    {
        return together(type, {{1, n}});
    }

    CycleTypes cycle_types(const std::vector<Permutation>& generators,
                           const CycleTypesLimits& limits,
                           const Checkpoint& checkpoint)
    {
        CycleTypes types{{CycleType(), ZZ(1)}};
        for (const auto& set : connected_sets(generators)) {
            const CycleTypes others = connected_types(set, limits, checkpoint);
            CycleTypes products;
            for (const auto& [a, m] : types) {
                checkpoint();
                for (const auto& [b, n] : others) {
                    ZZ elements(m);
                    elements *= n;
                    products[together(a, b)] += elements;
                }
                check_number_of_types(products.size(), limits);
            }
            types = std::move(products);
        }
        return types;
    }
}
