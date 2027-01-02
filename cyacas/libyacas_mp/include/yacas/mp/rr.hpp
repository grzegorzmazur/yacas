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

#ifndef YACAS_MP_RR_HPP
#define YACAS_MP_RR_HPP

#include "zz.hpp"

#include <compare>
#include <cstdint>
#include <stdexcept>

namespace yacas {
    namespace mp {
        /// @brief A floating-point number: an integer times a power of 10.
        /// @details The number has no precision of its own. add(), sub(), mul()
        /// and div() are told the number of significant decimal digits which
        /// the result gets, at least 1, and round it correctly: to the nearest
        /// number, and to an even last digit if there are two. Everything else
        /// is exact. There are no infinities, and 0 has no sign.
        class RR {
        public:
            typedef std::int64_t Exponent;

            /// @brief The largest exponent. The smallest one is -EXPONENT_MAX.
            static constexpr Exponent EXPONENT_MAX = 999'999'999'999'999'999;

            struct ExponentError : public std::range_error {
                ExponentError() :
                    std::range_error("yacas::mp::RR: exponent out of range")
                {
                }
            };

            struct DivisionByZeroError : public std::domain_error {
                DivisionByZeroError() :
                    std::domain_error(
                        "yacas::mp::RR: attempt to divide by zero")
                {
                }
            };

            /// @brief Construct 0.
            RR() = default;

            /// @brief Construct the number mantissa * 10^exponent.
            /// @throw ExponentError if the exponent is out of range.
            explicit RR(const ZZ& mantissa, Exponent exponent = 0);

            const ZZ& mantissa() const;
            Exponent exponent() const;

            /// @brief The number of digits before the decimal point, or minus
            /// the number of zeros behind it: m, if the absolute value is
            /// less than 10^m and not less than 10^(m-1). 0 has 0.
            Exponent magnitude() const;

            bool is_zero() const;
            bool is_positive() const;
            bool is_negative() const;

            void abs();
            void neg();

            /// @brief Round to this number of significant digits.
            void round(unsigned digits);

            /// @brief Compare the values: 1.50 and 1.5 are equivalent.
            friend std::weak_ordering operator<=>(const RR&, const RR&);
            friend bool operator==(const RR&, const RR&);

            friend RR add(const RR&, const RR&, unsigned digits);
            friend RR sub(const RR&, const RR&, unsigned digits);
            friend RR mul(const RR&, const RR&, unsigned digits);
            /// @throw DivisionByZeroError if the divisor is 0.
            friend RR div(const RR&, const RR&, unsigned digits);

        private:
            ZZ _mantissa;
            Exponent _exponent = 0;

            void check();
        };

        std::weak_ordering operator<=>(const RR&, const RR&);
        bool operator==(const RR&, const RR&);

        RR add(const RR&, const RR&, unsigned digits);
        RR sub(const RR&, const RR&, unsigned digits);
        RR mul(const RR&, const RR&, unsigned digits);
        RR div(const RR&, const RR&, unsigned digits);

        inline RR::RR(const ZZ& mantissa, Exponent exponent) :
            _mantissa(mantissa),
            _exponent(exponent)
        {
            check();
        }

        inline const ZZ& RR::mantissa() const { return _mantissa; }

        inline RR::Exponent RR::exponent() const { return _exponent; }

        inline bool RR::is_zero() const { return _mantissa.is_zero(); }

        inline bool RR::is_positive() const { return _mantissa.is_positive(); }

        inline bool RR::is_negative() const { return _mantissa.is_negative(); }

        inline void RR::abs() { _mantissa.abs(); }

        inline void RR::neg() { _mantissa.neg(); }

        inline void RR::check()
        {
            if (_mantissa.is_zero())
                _exponent = 0;
            else if (_exponent > EXPONENT_MAX || _exponent < -EXPONENT_MAX)
                throw ExponentError();
        }
    }
}

#endif
