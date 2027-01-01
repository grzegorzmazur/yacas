/*
 *
 * This file is part of yacas.
 * Yacas is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as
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

#ifndef YACAS_MP_ZZ_HPP
#define YACAS_MP_ZZ_HPP

#include "nn.hpp"

#include <concepts>
#include <limits>
#include <stdexcept>
#include <string>

namespace yacas {
    namespace mp {
        class ZZ {
        public:
            static const ZZ ZERO;
            static const ZZ ONE;
            static const ZZ TWO;
            static const ZZ TEN;

            struct ParseError : public std::invalid_argument {
                ParseError(std::string_view s, std::size_t) :
                    std::invalid_argument("yacas::mp::ZZ: error parsing " + std::string(s))
                {
                }
            };

            struct DivisionByZeroError : public std::domain_error {
                explicit DivisionByZeroError(std::string_view s) :
                    std::domain_error("yacas::mp::ZZ: attempt to divide " +
                                       std::string(s) + " by zero")
                {
                }
            };

            ZZ();
            /// from an integer of any type with up to 64 bits
            template <std::integral T> explicit ZZ(T);
            explicit ZZ(const NN&);
            explicit ZZ(std::string_view s, unsigned b = 10);

            template <class RndEngine>
            ZZ(unsigned no_bits, RndEngine& engine);

            bool operator==(int) const noexcept;
            bool operator!=(int) const noexcept;

            std::strong_ordering operator<=>(int) const noexcept;

            bool operator==(const ZZ&) const noexcept = default;

            /// @brief Ordering comparison.
            std::strong_ordering operator<=>(const ZZ&) const noexcept;

            ZZ& operator+=(int);
            ZZ& operator-=(int);
            ZZ& operator*=(int);
            /// rounds towards zero, as for int
            ZZ& operator/=(int);
            /// the remainder of /=, which has the sign of the dividend
            ZZ& operator%=(int);

            ZZ& operator+=(const ZZ&);
            ZZ& operator-=(const ZZ&);
            ZZ& operator*=(const ZZ&);
            /// rounds towards zero, as for int
            ZZ& operator/=(const ZZ&);
            /// the remainder of /=, which has the sign of the dividend
            ZZ& operator%=(const ZZ&);

            // The bits of a negative number are those of its two's complement,
            // with infinitely many ones in front, as in GMP.
            ZZ& operator<<=(unsigned);
            /// rounds down
            ZZ& operator>>=(unsigned);
            ZZ& operator|=(const ZZ&);
            ZZ& operator&=(const ZZ&);
            ZZ& operator^=(const ZZ&);

            bool is_zero() const;
            bool is_positive() const;
            bool is_negative() const;
            bool is_even() const;

            void clear();

            const NN& to_NN() const;

            /// the value as a T; throws std::out_of_range if it doesn't fit
            template <std::integral T> T to() const;
            std::string to_string(unsigned base = 10) const;

            void abs();
            void neg();

            void sqr();
            void pow(unsigned);

            unsigned long no_bits() const;
            unsigned long no_digits() const;

            bool test(unsigned long bit) const;
            void set(unsigned long bit);
            void clear(unsigned long bit);

        private:
            NN _nn;
            // never set for zero
            bool _neg;

            // the absolute value, also of the smallest int, whose negation
            // isn't an int
            static NN::Limb magnitude(int i) noexcept;
            void add(NN::Limb n, bool neg);
            // all bits inverted, which is -*this - 1
            void flip();
        };

        inline ZZ gcd(ZZ a, ZZ b)
        {
            a.abs();
            b.abs();

            return ZZ(gcd(a.to_NN(), b.to_NN()));
        }

        inline ZZ::ZZ() : _neg(false) {}

        template <std::integral T> ZZ::ZZ(T i) : _neg(i < 0)
        {
            static_assert(sizeof(T) <= sizeof(NN::Limb2));

            // unsigned, because -i doesn't exist for the smallest i
            const NN::Limb2 u = _neg ? 0 - static_cast<NN::Limb2>(i)
                                     : static_cast<NN::Limb2>(i);
            const NN::Limb low = static_cast<NN::Limb>(u);

            if (const NN::Limb high = static_cast<NN::Limb>(
                    u >> std::numeric_limits<NN::Limb>::digits)) {
                _nn = NN(high);
                _nn <<= std::numeric_limits<NN::Limb>::digits;
                _nn += low;
            } else {
                _nn = NN(low);
            }
        }

        inline ZZ::ZZ(const NN& n) : _nn(n), _neg(false) {}

        template <class RndEngine>
        ZZ::ZZ(unsigned no_bits, RndEngine& engine) :
            _nn(no_bits, engine),
            _neg(false)
        {
        }

        inline NN::Limb ZZ::magnitude(int i) noexcept
        {
            const NN::Limb n = static_cast<NN::Limb>(i);
            return i < 0 ? 0 - n : n;
        }

        inline bool ZZ::operator==(int i) const noexcept
        {
            return _neg == (i < 0) && _nn == magnitude(i);
        }

        inline bool ZZ::operator!=(int i) const noexcept
        {
            return !(*this == i);
        }

        inline std::strong_ordering ZZ::operator<=>(int i) const noexcept
        {
            if (_neg != (i < 0))
                return _neg ? std::strong_ordering::less
                            : std::strong_ordering::greater;

            return _neg ? magnitude(i) <=> _nn : _nn <=> magnitude(i);
        }

        inline std::strong_ordering ZZ::operator<=>(const ZZ& z) const noexcept
        {
            if (_neg && !z._neg)
                return std::strong_ordering::less;

            if (!_neg && z._neg)
                return std::strong_ordering::greater;

            if (_neg && z._neg)
                return z._nn <=> _nn;

            return _nn <=> z._nn;
        }

        // add n, or -n if neg
        inline void ZZ::add(NN::Limb n, bool neg)
        {
            if (_neg == neg) {
                _nn += n;
            } else if (_nn > n) {
                _nn -= n;
            } else {
                NN t(n);
                t -= _nn;
                _nn = std::move(t);
                _neg = neg;
            }

            if (_nn.is_zero())
                _neg = false;
        }

        inline ZZ& ZZ::operator+=(int i)
        {
            add(magnitude(i), i < 0);

            return *this;
        }

        inline ZZ& ZZ::operator-=(int i)
        {
            add(magnitude(i), i >= 0);

            return *this;
        }

        inline ZZ& ZZ::operator*=(int i)
        {
            _nn *= magnitude(i);
            _neg = _neg != (i < 0) && !_nn.is_zero();

            return *this;
        }

        inline ZZ& ZZ::operator/=(int i)
        {
            if (i == 0)
                throw DivisionByZeroError(to_string());

            _nn /= magnitude(i);
            _neg = _neg != (i < 0) && !_nn.is_zero();

            return *this;
        }

        inline ZZ& ZZ::operator%=(int i)
        {
            if (i == 0)
                throw DivisionByZeroError(to_string());

            _nn %= magnitude(i);

            if (_nn.is_zero())
                _neg = false;

            return *this;
        }

        inline ZZ& ZZ::operator+=(const ZZ& z)
        {
            if (_neg == z._neg) {
                _nn += z._nn;
                return *this;
            }

            if (_nn > z._nn) {
                _nn -= z._nn;
            } else {
                NN t(z._nn);
                t -= _nn;
                _nn = std::move(t);
                if (_nn.is_zero())
                    _neg = false;
                else
                    _neg = !_neg;
            }

            return *this;
        }

        inline ZZ& ZZ::operator-=(const ZZ& z)
        {
            if (_neg != z._neg) {
                _nn += z._nn;
                return *this;
            }

            if (_nn > z._nn) {
                _nn -= z._nn;
            } else {
                NN t(z._nn);
                t -= _nn;
                _nn = std::move(t);
                if (_nn.is_zero())
                    _neg = false;
                else
                    _neg = !_neg;
            }

            return *this;
        }

        inline ZZ& ZZ::operator*=(const ZZ& z)
        {
            if (is_zero())
                return *this;

            if (z.is_zero()) {
                clear();
                return *this;
            }

            if (z._neg)
                _neg = !_neg;

            _nn *= z._nn;

            return *this;
        }

        inline ZZ& ZZ::operator/=(const ZZ& z)
        {
            if (z.is_zero())
                throw DivisionByZeroError(to_string());

            if (z._neg)
                _neg = !_neg;

            _nn /= z._nn;

            if (_nn.is_zero())
                _neg = false;

            return *this;
        }

        inline ZZ& ZZ::operator%=(const ZZ& z)
        {
            if (z.is_zero())
                throw DivisionByZeroError(to_string());

            _nn %= z._nn;

            if (_nn.is_zero())
                _neg = false;

            return *this;
        }

        inline ZZ& ZZ::operator<<=(unsigned n)
        {
            _nn <<= n;
            return *this;
        }

        inline void ZZ::flip()
        {
            if (_neg)
                _nn -= 1;
            else
                _nn += 1;

            _neg = !_neg;
        }

        inline ZZ& ZZ::operator>>=(unsigned n)
        {
            if (_neg) {
                flip();
                _nn >>= n;
                flip();
            } else {
                _nn >>= n;
            }

            return *this;
        }

        inline ZZ& ZZ::operator|=(const ZZ& z)
        {
            if (!_neg && !z._neg) {
                _nn |= z._nn;
                return *this;
            }

            // a | b = ~(~a & ~b)
            ZZ t(z);
            t.flip();
            flip();
            *this &= t;
            flip();

            return *this;
        }

        inline ZZ& ZZ::operator&=(const ZZ& z)
        {
            if (!_neg && !z._neg) {
                _nn &= z._nn;
            } else if (_neg && z._neg) {
                // a & b = ~(~a | ~b)
                ZZ t(z);
                t.flip();
                flip();
                _nn |= t._nn;
                flip();
            } else if (_neg) {
                // a & b = b ^ (~a & b)
                flip();
                _nn &= z._nn;
                _nn ^= z._nn;
            } else {
                // a & b = a ^ (a & ~b)
                ZZ t(z);
                t.flip();
                t._nn &= _nn;
                _nn ^= t._nn;
            }

            return *this;
        }

        inline ZZ& ZZ::operator^=(const ZZ& z)
        {
            if (!z._neg) {
                // ~a ^ b = ~(a ^ b)
                const bool neg = _neg;
                if (neg)
                    flip();
                _nn ^= z._nn;
                if (neg)
                    flip();
                return *this;
            }

            // a ^ b = ~(a ^ ~b)
            ZZ t(z);
            t.flip();
            *this ^= t;
            flip();

            return *this;
        }

        inline void ZZ::abs()
        {
            _neg = false;
        }

        inline void ZZ::neg()
        {
            if (!is_zero())
                _neg = !_neg;
        }

        inline void ZZ::sqr()
        {
            _neg = false;
            _nn.sqr();
        }

        inline void ZZ::pow(unsigned n)
        {
            if (n % 2 == 0)
                _neg = false;

            _nn.pow(n);
        }

        inline unsigned long ZZ::no_bits() const { return _nn.no_bits(); }

        inline unsigned long ZZ::no_digits() const { return _nn.no_digits(); }

        inline bool ZZ::test(unsigned long bit) const
        {
            if (!_neg)
                return _nn.test(bit);

            ZZ t(*this);
            t.flip();
            return !t._nn.test(bit);
        }

        inline void ZZ::set(unsigned long bit)
        {
            if (_neg) {
                flip();
                _nn.clear(bit);
                flip();
            } else {
                _nn.set(bit);
            }
        }

        inline void ZZ::clear(unsigned long bit)
        {
            if (_neg) {
                flip();
                _nn.set(bit);
                flip();
            } else {
                _nn.clear(bit);
            }
        }

        inline bool ZZ::is_zero() const { return _nn.is_zero(); }

        inline bool ZZ::is_positive() const
        {
            if (is_zero())
                return false;

            return !_neg;
        }

        inline bool ZZ::is_negative() const { return _neg; }

        inline bool ZZ::is_even() const { return _nn.is_even(); }

        inline void ZZ::clear()
        {
            _nn.clear();
            _neg = false;
        }

        inline const NN& ZZ::to_NN() const
        {
            assert(!_neg);

            return _nn;
        }

        template <std::integral T> T ZZ::to() const
        {
            static_assert(sizeof(T) <= sizeof(NN::Limb2));

            const LimbsVector& limbs = _nn.limbs();

            // the largest absolute value of a T with this sign
            NN::Limb2 limit = std::numeric_limits<T>::max();
            if (_neg)
                limit = std::signed_integral<T> ? limit + 1 : 0;

            NN::Limb2 u = 0;
            if (limbs.size() > 0)
                u = limbs[0];
            if (limbs.size() > 1)
                u += static_cast<NN::Limb2>(limbs[1])
                     << std::numeric_limits<NN::Limb>::digits;

            if (limbs.size() > 2 || u > limit)
                throw std::out_of_range("yacas::mp::ZZ: " + to_string() +
                                        " is out of range");

            return static_cast<T>(_neg ? 0 - u : u);
        }

        inline ::std::ostream& operator<<(::std::ostream& os, const ZZ& z)
        {
            unsigned base = 10;
            if (os.flags() & std::ios::hex)
                base = 16;
            if (os.flags() & std::ios::oct)
                base = 8;

            return os << z.to_string(base);
        }

        inline ::std::istream& operator>>(::std::istream& os, ZZ& z)
        {
            unsigned base = 10;
            if (os.flags() & std::ios::hex)
                base = 16;
            if (os.flags() & std::ios::oct)
                base = 8;

            std::string s;
            os >> s;
            z = ZZ(s, base);

            return os;
        }
    }
}

#endif
