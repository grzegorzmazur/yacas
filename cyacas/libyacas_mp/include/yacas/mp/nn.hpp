/*
 *
 * This file is part of yacas.
 * Yacas is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesset General Public License as
 * published by the Free Software Foundation, either version 2.1
 * of the License, or (at your option) any later version.
 *
 * Yacas is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public
 * License along with yacas.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#ifndef YACAS_MP_NN_HPP
#define YACAS_MP_NN_HPP

#include <algorithm>
#include <cassert>
#include <climits>
#include <iostream>
#include <random>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

#include "limbs_vector.hpp"

namespace yacas {
    namespace mp {
        class NN {
        public:
            typedef std::uint32_t Limb;
            typedef std::uint64_t Limb2;

            static const NN ZERO;
            static const NN ONE;
            static const NN TWO;
            static const NN TEN;

            static unsigned PARSE_DC_THRESHOLD;
            static unsigned TO_STRING_DC_THRESHOLD;
            static unsigned DIV_REM_DC_THRESHOLD;

            static unsigned MUL_TOOM22_THRESHOLD;
            static unsigned MUL_TOOM33_THRESHOLD;

            struct ParseError : public std::invalid_argument {
                ParseError(std::string_view s, std::size_t) :
                    std::invalid_argument("yacas::mp::NN: error parsing " +
                                          std::string(s))
                {
                }
            };

            struct DivisionByZeroError : public std::domain_error {
                explicit DivisionByZeroError(std::string_view s) :
                    std::domain_error("yacas::mp::NN: attempt to divide " +
                                      std::string(s) + " by zero")
                {
                }
            };

            NN() = default;

            explicit NN(Limb);

            /// @brief Construct from a vector of limbs.
            explicit NN(const std::vector<Limb>&);

            /// @brief Construct from a string.
            /// @param s The string to parse: digits, with nothing but space
            /// around them.
            /// @param b The base of the number, from 2 to 36.
            /// @throw ParseError if the string cannot be parsed.
            explicit NN(std::string_view, unsigned b = 10);

            /// @brief Construct a random number with up to the given number of
            /// bits, all of them equally probable.
            template <class RndEngine> NN(unsigned no_bits, RndEngine& engine);

            bool operator==(Limb) const noexcept;
            bool operator!=(Limb) const noexcept;
            std::strong_ordering operator<=>(Limb) const noexcept;

            /// @brief Equality comparison.
            bool operator==(const NN&) const noexcept = default;
            /// @brief Ordering comparison.
            std::strong_ordering operator<=>(const NN&) const noexcept;

            NN& operator+=(Limb);
            NN& operator-=(Limb);
            NN& operator*=(Limb);
            NN& operator/=(Limb);
            NN& operator%=(Limb);

            NN& operator+=(const NN&);
            NN& operator-=(const NN&);
            NN& operator*=(const NN&);
            NN& operator/=(const NN&);
            NN& operator%=(const NN&);

            /// @brief Divide. The number becomes the quotient.
            /// @return The remainder.
            /// @throw DivisionByZeroError if the divisor is 0.
            Limb div_rem(Limb);
            NN div_rem(const NN&);

            NN& operator<<=(unsigned);
            NN& operator>>=(unsigned);
            NN& operator|=(const NN&);
            NN& operator&=(const NN&);
            NN& operator^=(const NN&);

            bool is_zero() const;
            bool is_even() const;

            void clear();

            unsigned to_unsigned() const;

            /// @brief Return the number as a string.
            std::string to_string(unsigned base = 10) const;

            void sqr();
            void pow(unsigned);

            /// @brief Return the number of bits.
            unsigned long no_bits() const;
            /// @brief Return the number of decimal digits.
            unsigned long no_digits() const;

            /// @brief Test a bit. Those above the number are not set.
            bool test(unsigned long bit) const;
            /// @brief Set a bit, also above the number.
            void set(unsigned long bit);
            /// @brief Clear a bit.
            void clear(unsigned long bit);

            /// @brief Return the limbs.
            const LimbsVector& limbs() const;

            friend NN gcd(NN a, NN b);

        private:
            static constexpr int LIMB_BITS = sizeof(Limb) * CHAR_BIT;
            static constexpr int LIMB2_BITS = sizeof(Limb2) * CHAR_BIT;

            static constexpr Limb LIMB_MAX = std::numeric_limits<Limb>::max();

            static constexpr Limb2 BASE = static_cast<Limb2>(LIMB_MAX) + 1;

            LimbsVector _limbs;

            template <typename Iter> NN(Iter b, Iter e)
            {
                std::copy(b, e, std::back_inserter(_limbs));
                drop_zeros();
            }

            /// the number made of the limbs in this range, which can go beyond
            /// the end
            NN part(std::size_t from, std::size_t to) const;

            void drop_zeros();

            void add(Limb);
            void sub(Limb);
            void mul(Limb);
            void div(Limb);
            void rem(Limb);

            void shift_left(unsigned n);
            void shift_right(unsigned n);

            // the argument is shifted left by this number of limbs, not bits
            void add(const NN&, unsigned shift = 0);
            void sub(const NN&, unsigned shift = 0);
            void mul(const NN&);
            void div(const NN&);
            void rem(const NN&);

            void sqr_bc();
            void sqr_toom22();
            void sqr_toom33();

            void mul_bc(const NN&);
            void mul_toom22(const NN&);
            void mul_toom33(const NN&);
            void mul_unbalanced(const NN&);

            NN div_rem_normalized(const NN&);
            NN div_rem_bc(const NN&);
            NN div_rem_unbalanced(const NN&);
            NN div_rem_dc(const NN&);
            NN div_rem_upper(const NN& d, std::size_t k, std::size_t lowest);

            void parse_bc(std::string_view digits, unsigned base);
            void parse_dc(std::string_view digits,
                          unsigned base,
                          const std::vector<NN>& powers,
                          std::size_t no_powers);

            void append_digits(std::string& s,
                               unsigned base,
                               const std::vector<NN>& powers,
                               std::size_t no_powers,
                               std::size_t width);
            void append_digits_bc(std::string& s,
                                  unsigned base,
                                  std::size_t width);
        };

        NN gcd(NN a, NN b);

        inline NN::NN(Limb n)
        {
            if (n != 0)
                _limbs.push_back(n);
        }

        inline NN::NN(const std::vector<Limb>& limbs) : _limbs(limbs)
        {
            drop_zeros();
        }

        template <class RndEngine> NN::NN(unsigned no_bits, RndEngine& engine)
        {
            const unsigned no_full_limbs = no_bits / LIMB_BITS;
            const unsigned excess_bits = no_bits % LIMB_BITS;

            _limbs.reserve(no_full_limbs + 1);

            std::uniform_int_distribution<Limb> distribution(0, LIMB_MAX);

            for (unsigned i = 0; i < no_full_limbs; ++i)
                _limbs.push_back(distribution(engine));

            if (excess_bits)
                _limbs.push_back(distribution(engine) >>
                                 (LIMB_BITS - excess_bits));

            drop_zeros();
        }

        inline bool NN::operator==(Limb n) const noexcept
        {
            // zero has no limbs
            if (n == 0)
                return _limbs.empty();

            return _limbs.size() == 1 && _limbs.front() == n;
        }

        inline bool NN::operator!=(Limb n) const noexcept
        {
            return !(*this == n);
        }

        inline std::strong_ordering NN::operator<=>(Limb n) const noexcept
        {
            if (_limbs.size() == 1) {
                if (_limbs.front() < n)
                    return std::strong_ordering::less;
                if (_limbs.front() > n)
                    return std::strong_ordering::greater;
                return std::strong_ordering::equal;
            }

            if (_limbs.empty()) {
                if (n == 0)
                    return std::strong_ordering::equal;
                else
                    return std::strong_ordering::less;
            }

            return std::strong_ordering::greater;
        }


        inline std::strong_ordering NN::operator<=>(const NN& n) const noexcept
        {
            if (_limbs.size() < n._limbs.size())
                return std::strong_ordering::less;

            if (_limbs.size() > n._limbs.size())
                return std::strong_ordering::greater;

            return std::lexicographical_compare_three_way(_limbs.crbegin(),
                                                          _limbs.crend(),
                                                          n._limbs.crbegin(),
                                                          n._limbs.crend());
        }

        inline NN& NN::operator+=(Limb n)
        {
            add(n);
            return *this;
        }

        inline NN& NN::operator-=(Limb n)
        {
            sub(n);
            return *this;
        }

        inline NN& NN::operator*=(Limb n)
        {
            mul(n);
            return *this;
        }

        inline NN& NN::operator/=(Limb n)
        {
            div_rem(n);
            return *this;
        }

        inline NN& NN::operator%=(Limb n)
        {
            _limbs = {div_rem(n)};
            drop_zeros();
            return *this;
        }

        inline NN& NN::operator+=(const NN& n)
        {
            add(n);
            return *this;
        }

        inline NN& NN::operator-=(const NN& n)
        {
            sub(n);
            return *this;
        }

        inline NN& NN::operator*=(const NN& n)
        {
            mul(n);
            return *this;
        }

        inline NN& NN::operator/=(const NN& n)
        {
            div(n);
            return *this;
        }

        inline NN& NN::operator%=(const NN& n)
        {
            rem(n);
            return *this;
        }

        inline NN& NN::operator<<=(unsigned n)
        {
            shift_left(n);
            return *this;
        }

        inline NN& NN::operator>>=(unsigned n)
        {
            shift_right(n);
            return *this;
        }

        inline NN& NN::operator|=(const NN& b)
        {
            const unsigned n = static_cast<unsigned>(b._limbs.size());

            if (_limbs.size() < n)
                _limbs.resize(n, 0);

            Limb* p = _limbs.data();
            const Limb* q = b._limbs.data();

            for (unsigned i = 0; i < n; ++i)
                *p++ |= *q++;

            return *this;
        }

        inline NN& NN::operator&=(const NN& b)
        {
            const unsigned n = static_cast<unsigned>(b._limbs.size());

            if (_limbs.size() > n)
                _limbs.resize(n);

            const unsigned m = static_cast<unsigned>(_limbs.size());

            Limb* p = _limbs.data();
            const Limb* q = b._limbs.data();

            for (unsigned i = 0; i < m; ++i)
                *p++ &= *q++;

            drop_zeros();

            return *this;
        }

        inline NN& NN::operator^=(const NN& b)
        {
            const unsigned n = static_cast<unsigned>(b._limbs.size());

            if (_limbs.size() < n)
                _limbs.resize(n, 0);

            Limb* p = _limbs.data();
            const Limb* q = b._limbs.data();

            for (unsigned i = 0; i < n; ++i)
                *p++ ^= *q++;

            drop_zeros();

            return *this;
        }

        inline unsigned long NN::no_bits() const
        {
            if (is_zero())
                return 1;

#ifdef _MSC_VER
            unsigned long index = 0;
            _BitScanReverse(&index, _limbs.back());
            return static_cast<unsigned>(_limbs.size() * LIMB_BITS - (31 - index));
#else
            return static_cast<unsigned>(_limbs.size() * LIMB_BITS - __builtin_clz(_limbs.back()));
#endif
        }

        inline unsigned long NN::no_digits() const
        {
            if (is_zero())
                return 1;

            // 646456993 / 2^31 ~ log10(2); multiply in 64 bits, since
            // unsigned long is only 32 bits wide on Windows
            const unsigned n = static_cast<unsigned>(
                (static_cast<Limb2>(no_bits() + 1) * 646456993) >> 31);

            NN t = TEN;
            t.pow(n);

            return *this < t ? n : n + 1;
        }

        inline bool NN::test(unsigned long bit) const
        {
            const unsigned long i = bit / LIMB_BITS;
            return i < _limbs.size() && (_limbs[i] >> (bit % LIMB_BITS)) & 1;
        }

        inline void NN::set(unsigned long bit)
        {
            const unsigned long i = bit / LIMB_BITS;
            if (i >= _limbs.size())
                _limbs.resize(i + 1, 0);

            _limbs[i] |= static_cast<Limb>(1) << (bit % LIMB_BITS);
        }

        inline void NN::clear(unsigned long bit)
        {
            const unsigned long i = bit / LIMB_BITS;
            if (i >= _limbs.size())
                return;

            _limbs[i] &= ~(static_cast<Limb>(1) << (bit % LIMB_BITS));

            drop_zeros();
        }

        inline bool NN::is_zero() const { return _limbs.empty(); }

        inline bool NN::is_even() const
        {
            if (is_zero())
                return true;

            return !(_limbs.front() & 1);
        }

        inline void NN::clear() { _limbs.clear(); }

        inline unsigned NN::to_unsigned() const
        {
            if (is_zero())
                return 0;

            return _limbs.front();
        }

        inline void NN::drop_zeros()
        {
            while (!_limbs.empty() && (_limbs.back() == 0))
                _limbs.pop_back();
        }

        inline const LimbsVector& NN::limbs() const { return _limbs; }

        inline ::std::ostream& operator<<(::std::ostream& os, const NN& n)
        {
            unsigned base = 10;
            if (os.flags() & std::ios::hex)
                base = 16;
            if (os.flags() & std::ios::oct)
                base = 8;

            return os << n.to_string(base);
        }

        inline ::std::istream& operator>>(::std::istream& os, NN& n)
        {
            unsigned base = 10;
            if (os.flags() & std::ios::hex)
                base = 16;
            if (os.flags() & std::ios::oct)
                base = 8;

            std::string s;
            os >> s;
            n = NN(s, base);

            return os;
        }
    }
}

#endif
