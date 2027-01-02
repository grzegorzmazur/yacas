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

#include "test_numbers.hpp"

#include "yacas/mp/rr.hpp"

#include <gtest/gtest.h>

#include <algorithm>
#include <compare>
#include <cstdint>
#include <string>
#include <string_view>

using namespace yacas::mp;

// a number written as an integer and an exponent
static RR rr(std::string_view mantissa, RR::Exponent exponent = 0)
{
    return RR(ZZ(mantissa), exponent);
}

static std::string str(const RR& x)
{
    return x.mantissa().to_string() + "e" + std::to_string(x.exponent());
}

static ZZ power_of_10(unsigned n)
{
    ZZ p(10);
    p.pow(n);
    return p;
}

TEST(YMP_RRTest, construction)
{
    const RR zero;
    ASSERT_TRUE(zero.is_zero());
    ASSERT_FALSE(zero.is_negative());
    ASSERT_FALSE(zero.is_positive());
    ASSERT_EQ(str(zero), "0e0");
    ASSERT_EQ(str(rr("0", 17)), "0e0");

    const RR a = rr("-125", -2);
    ASSERT_EQ(a.mantissa(), ZZ(-125));
    ASSERT_EQ(a.exponent(), -2);
    ASSERT_TRUE(a.is_negative());

    ASSERT_NO_THROW(rr("1", RR::EXPONENT_MAX));
    ASSERT_NO_THROW(rr("1", -RR::EXPONENT_MAX));
    ASSERT_THROW(rr("1", RR::EXPONENT_MAX + 1), RR::ExponentError);
    ASSERT_THROW(rr("1", -RR::EXPONENT_MAX - 1), RR::ExponentError);
}

TEST(YMP_RRTest, magnitude)
{
    ASSERT_EQ(RR().magnitude(), 0);
    ASSERT_EQ(rr("1").magnitude(), 1);
    ASSERT_EQ(rr("9").magnitude(), 1);
    ASSERT_EQ(rr("10").magnitude(), 2);
    ASSERT_EQ(rr("-125", -2).magnitude(), 1);
    ASSERT_EQ(rr("125", -3).magnitude(), 0);
    ASSERT_EQ(rr("125", -5).magnitude(), -2);
    ASSERT_EQ(rr("-10", -5).magnitude(), -3);

    // on both sides of every power of 10
    for (unsigned n = 1; n <= 1300; ++n) {
        ZZ p(power_of_10(n));
        ASSERT_EQ(RR(p).magnitude(), n + 1);
        p -= 1;
        ASSERT_EQ(RR(p).magnitude(), n);
    }

    // and for every number of bits
    ZZ p(1);
    for (unsigned n = 1; n <= 1000; ++n) {
        p *= 2;
        ASSERT_EQ(RR(p).magnitude(), static_cast<int>(p.to_string().size()));
    }
}

TEST(YMP_RRTest, round)
{
    const auto rounded = [](std::string_view mantissa, unsigned digits) {
        RR x = rr(mantissa);
        x.round(digits);
        return str(x);
    };

    ASSERT_EQ(rounded("12345", 5), "12345e0");
    ASSERT_EQ(rounded("12345", 9), "12345e0");
    ASSERT_EQ(rounded("12344", 4), "1234e1");
    ASSERT_EQ(rounded("12346", 4), "1235e1");
    ASSERT_EQ(rounded("-12346", 4), "-1235e1");

    // half to even
    ASSERT_EQ(rounded("12345", 4), "1234e1");
    ASSERT_EQ(rounded("12355", 4), "1236e1");
    ASSERT_EQ(rounded("-12345", 4), "-1234e1");
    ASSERT_EQ(rounded("-12355", 4), "-1236e1");
    ASSERT_EQ(rounded("123450000000000000000", 4), "1234e17");
    ASSERT_EQ(rounded("123450000000000000001", 4), "1235e17");
    ASSERT_EQ(rounded("123449999999999999999", 4), "1234e17");

    // one digit more
    ASSERT_EQ(rounded("9994", 3), "999e1");
    ASSERT_EQ(rounded("9995", 3), "100e2");
    ASSERT_EQ(rounded("95", 1), "1e2");
    ASSERT_EQ(rounded("-99999999999999999999", 1), "-1e20");

    RR x = rr("99", RR::EXPONENT_MAX);
    ASSERT_THROW(x.round(1), RR::ExponentError);
}

TEST(YMP_RRTest, sign)
{
    RR x = rr("-125", -2);
    x.neg();
    ASSERT_EQ(str(x), "125e-2");
    x.neg();
    ASSERT_EQ(str(x), "-125e-2");
    x.abs();
    ASSERT_EQ(str(x), "125e-2");

    RR zero;
    zero.neg();
    ASSERT_FALSE(zero.is_negative());
}

TEST(YMP_RRTest, comparison)
{
    // in ascending order
    const RR numbers[] = {rr("-1", 1000000000000),
                          rr("-2", 3),
                          rr("-1999"),
                          rr("-15", -1),
                          rr("-1"),
                          rr("-1", -1000000000000),
                          RR(),
                          rr("1", -1000000000000),
                          rr("999", -3),
                          rr("1"),
                          rr("1000000000000000000000000000001", -30),
                          rr("15", -1),
                          rr("1999"),
                          rr("2", 3),
                          rr("1", 1000000000000)};

    for (const RR& a : numbers)
        for (const RR& b : numbers) {
            ASSERT_EQ(a <=> b, &a <=> &b) << str(a) << " " << str(b);
            ASSERT_EQ(a == b, &a == &b);
        }

    // the same value
    ASSERT_EQ(rr("15", -1), rr("150", -2));
    ASSERT_EQ(rr("15000000000000000000000", -22), rr("15", -1));
    ASSERT_EQ(rr("-1", 3), rr("-1000"));
    ASSERT_FALSE(rr("1", 3) < rr("1000"));
}

TEST(YMP_RRTest, arithmetic)
{
    ASSERT_EQ(add(rr("1", -1), rr("2", -1), 10), rr("3", -1));
    ASSERT_EQ(sub(rr("3", -1), rr("3", -1), 10), RR());
    ASSERT_EQ(mul(rr("11", -1), rr("11", -1), 10), rr("121", -2));
    ASSERT_EQ(div(rr("1"), rr("8"), 10), rr("125", -3));

    ASSERT_EQ(str(div(rr("1"), rr("3"), 10)), "3333333333e-10");
    ASSERT_EQ(str(div(rr("2"), rr("3"), 10)), "6666666667e-10");
    ASSERT_EQ(str(div(rr("-2"), rr("3"), 1)), "-7e-1");
    ASSERT_EQ(str(mul(rr("99"), rr("99"), 1)), "1e4");

    ASSERT_TRUE(mul(rr("5", 7), RR(), 10).is_zero());
    ASSERT_TRUE(div(RR(), rr("-5", 7), 10).is_zero());
    ASSERT_THROW(div(rr("1"), RR(), 10), RR::DivisionByZeroError);
    ASSERT_THROW(div(RR(), RR(), 10), RR::DivisionByZeroError);

    // a number and itself
    RR x = rr("15", -1);
    x = add(x, x, 10);
    ASSERT_EQ(x, rr("3"));
    x = sub(x, x, 10);
    ASSERT_TRUE(x.is_zero());

    // the number of digits is the one of the result, not of the operands
    ASSERT_EQ(add(rr("123456"), RR(), 3), rr("123", 3));
    ASSERT_EQ(add(RR(), rr("123456"), 3), rr("123", 3));
    ASSERT_EQ(sub(rr("123456"), rr("123455"), 1), rr("1"));
}

TEST(YMP_RRTest, exponents)
{
    const RR large = rr("1", RR::EXPONENT_MAX);
    const RR small = rr("1", -RR::EXPONENT_MAX);

    ASSERT_EQ(mul(large, small, 10), rr("1"));
    ASSERT_EQ(add(large, small, 10), large);
    ASSERT_EQ(sub(small, large, 10), rr("-1", RR::EXPONENT_MAX));
    ASSERT_THROW(mul(large, large, 10), RR::ExponentError);
    ASSERT_THROW(mul(small, small, 10), RR::ExponentError);
    ASSERT_THROW(div(large, small, 10), RR::ExponentError);
    ASSERT_THROW(div(small, large, 10), RR::ExponentError);
}

// A number which is far too small to change the digits can still decide how
// they are rounded
TEST(YMP_RRTest, small_terms)
{
    const RR x = rr("12345");

    for (const RR::Exponent e : {-1, -2, -3, -4, -5, -6, -10, -100, -1000000}) {
        const RR y = rr("1", e);
        ASSERT_EQ(add(x, y, 4), rr("1235", 1)) << e;
        ASSERT_EQ(add(y, x, 4), rr("1235", 1)) << e;
        ASSERT_EQ(sub(x, y, 4), rr("1234", 1)) << e;
        ASSERT_EQ(sub(y, x, 4), rr("-1234", 1)) << e;
    }

    // below a power of 10 the digits are smaller
    ASSERT_EQ(sub(rr("1"), rr("1", -5), 5), rr("99999", -5));
    ASSERT_EQ(sub(rr("1"), rr("1", -6), 5), rr("1"));
    ASSERT_EQ(sub(rr("1"), rr("5", -6), 5), rr("1"));
    ASSERT_EQ(sub(rr("1"), rr("5000001", -12), 5), rr("99999", -5));
    ASSERT_EQ(sub(rr("1"), rr("1", -1000000), 5), rr("1"));
    ASSERT_EQ(sub(rr("1", 1000000), rr("1"), 5), rr("1", 1000000));
}

static unsigned long no_digits(const RR& x)
{
    ZZ m(x.mantissa());
    m.abs();
    return m.to_NN().no_digits();
}

// Check that r is n/d * 10^e, rounded correctly
static void check_rounded(const RR& r,
                          const ZZ& n,
                          const ZZ& d,
                          RR::Exponent e,
                          unsigned digits)
{
    // everything times |d|, and as integers
    const RR::Exponent end = std::min(e, r.exponent());

    ZZ exact(n);
    exact *= power_of_10(e - end);
    if (d.is_negative())
        exact.neg();

    // one unit in the last place of r
    ZZ unit(d);
    unit.abs();
    unit *= power_of_10(r.exponent() - end);

    ZZ error(r.mantissa());
    error *= unit;
    error -= exact;
    error.abs();

    if (error.is_zero()) {
        ASSERT_LE(no_digits(r), digits);
        return;
    }

    ASSERT_EQ(no_digits(r), digits);

    error *= 2;
    ASSERT_LE(error, unit);
    ASSERT_TRUE(error < unit || r.mantissa().is_even());
}

// Random numbers with this number of digits. Many of the digits are 0 and 9,
// and some numbers end in 5 and zeros
static ZZ random_digits(test::Numbers& numbers, unsigned no_digits)
{
    std::string s;
    const unsigned kind = numbers.random() % 4;
    for (unsigned i = 0; i < no_digits; ++i) {
        const unsigned x = numbers.random() / 16;
        if (kind == 0)
            s += x % 2 ? '0' : '9';
        else if (kind == 1 && i > no_digits / 2)
            s += i == no_digits / 2 + 1 ? '5' : '0';
        else
            s += static_cast<char>('0' + x % 10);
    }

    ZZ z(s);
    if (numbers.random() / 16 % 2)
        z.neg();
    return z;
}

TEST(YMP_RRTest, random_calculations)
{
    test::Numbers numbers;

    const auto random = [&numbers](unsigned n) {
        return numbers.random() / 16 % n;
    };

    for (int i = 0; i < 20000; ++i) {
        const unsigned digits = 1 + random(i % 50 == 0 ? 400 : 30);
        const ZZ m = random_digits(numbers, 1 + random(2 * digits));
        const ZZ n = random_digits(numbers, 1 + random(2 * digits));
        const RR::Exponent e = static_cast<int>(random(80)) - 40;
        const RR::Exponent f = static_cast<int>(random(80)) - 40;
        const RR a(m, e);
        const RR b(n, f);

        ZZ t(m);
        t *= n;
        check_rounded(mul(a, b, digits), t, ZZ(1), e + f, digits);

        if (!n.is_zero())
            check_rounded(div(a, b, digits), m, n, e - f, digits);

        const RR::Exponent g = std::min(e, f);
        t = m;
        t *= power_of_10(e - g);
        ZZ u(n);
        u *= power_of_10(f - g);
        t += u;
        check_rounded(add(a, b, digits), t, ZZ(1), g, digits);
        t -= u;
        t -= u;
        check_rounded(sub(a, b, digits), t, ZZ(1), g, digits);
        ASSERT_EQ(a <=> b, t <=> ZZ(0));

        if (HasFatalFailure())
            FAIL() << str(a) << " " << str(b) << " " << digits;
    }
}
