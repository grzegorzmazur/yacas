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
#include <cmath>
#include <compare>
#include <limits>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>

using namespace yacas::mp;

// a number written as an integer and an exponent
static RR rr(std::string_view mantissa, RR::Exponent exponent = 0)
{
    return RR(ZZ(mantissa), exponent);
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
    ASSERT_EQ(zero.to_string(), "0");
    ASSERT_EQ(rr("0", 17).to_string(), "0");

    const RR a = rr("-125", -2);
    ASSERT_EQ(a.mantissa(), ZZ(-125));
    ASSERT_EQ(a.exponent(), -2);
    ASSERT_TRUE(a.is_negative());

    ASSERT_NO_THROW(rr("1", RR::EXPONENT_MAX));
    ASSERT_NO_THROW(rr("1", -RR::EXPONENT_MAX));
    ASSERT_THROW(rr("1", RR::EXPONENT_MAX + 1), RR::ExponentError);
    ASSERT_THROW(rr("1", -RR::EXPONENT_MAX - 1), RR::ExponentError);
}

TEST(YMP_RRTest, integers)
{
    ASSERT_EQ(RR(0).to_string(), "0");
    ASSERT_EQ(RR(-7).to_string(), "-7");
    ASSERT_EQ(RR(7, -3).to_string(), "7e-3");

    // not by way of a double
    ASSERT_EQ(RR(9223372036854775807).to_string(), "9223372036854775807");
}

TEST(YMP_RRTest, parse)
{
    const std::pair<const char*, const char*> numbers[] = {
        {"0", "0"},
        {"-0", "0"},
        {"0.000", "0"},
        {"0e5", "0"},
        {"0e99999999999999999999999", "0"},
        {"12", "12"},
        {"+12", "12"},
        {"-12", "-12"},
        {"1200", "1200"},
        {"12.", "12"},
        {"12.00", "12"},
        {"1.50", "15e-1"},
        {"-.5", "-5e-1"},
        {"-0.05", "-5e-2"},
        {"0.100", "1e-1"},
        {"1e5", "1e5"},
        {"1E5", "1e5"},
        {"1.e+5", "1e5"},
        {"1.25e-7", "125e-9"},
        {"125.25e2", "12525"},
        {" \t-1.5\n", "-15e-1"},
        {"1e999999999999999999", "1e999999999999999999"},
        {"1.5e-999999999999999998", "15e-999999999999999999"},
        {"1.23456789012345678901234567890123456789",
         "123456789012345678901234567890123456789e-38"}};

    for (const auto& [text, number] : numbers) {
        ASSERT_EQ(RR(text).to_string(), number) << text;
        ASSERT_EQ(RR(number).to_string(), number);
    }

    for (const char* text :
         {"",     " ",    "-",    "+",      ".",    "-.",   "e5",  ".e5",
          "1e",   "1e-",  "1e+",  "1e1.5",  "1.2.3", "--1", "+-1", "1 2",
          "- 1",  "1 e5", "1e 5", "0x10",   "1,5",  "inf",  "nan", "1f",
          "1e5e5", "1.-5"})
        ASSERT_THROW(RR{std::string_view(text)}, RR::ParseError) << text;

    for (const char* text : {"1e1000000000000000000",
                             "1e-1000000000000000000",
                             "0.1e-999999999999999999",
                             "-1e9223372036854775807",
                             "1e9223372036854775808",
                             "1e-99999999999999999999999999999999999999"})
        ASSERT_THROW(RR{std::string_view(text)}, RR::ExponentError) << text;

    try {
        const RR x(" 1x");
        FAIL() << x;
    } catch (const RR::ParseError& e) {
        ASSERT_STREQ(e.what(), "yacas::mp::RR: error parsing  1x");
    }
}

TEST(YMP_RRTest, integer_part)
{
    struct {
        const char* number;
        const char* trunc;
        const char* floor;
        bool is_integer;
    } const numbers[] = {{"0", "0", "0", true},
                         {"17", "17", "17", true},
                         {"-17e2", "-1700", "-1700", true},
                         {"1700e-2", "17", "17", true},
                         {"-1700e-2", "-17", "-17", true},
                         {"1.7", "1", "1", false},
                         {"-1.7", "-1", "-2", false},
                         {"0.999", "0", "0", false},
                         {"-0.999", "0", "-1", false},
                         {"-1e-999999999999999999", "0", "-1", false},
                         {"99999999999999999999.5",
                          "99999999999999999999",
                          "99999999999999999999",
                          false},
                         {"-99999999999999999999.5",
                          "-99999999999999999999",
                          "-100000000000000000000",
                          false}};

    for (const auto& n : numbers) {
        const RR x(n.number);
        ASSERT_EQ(x.trunc(), ZZ(n.trunc)) << x;
        ASSERT_EQ(x.floor(), ZZ(n.floor)) << x;
        ASSERT_EQ(x.is_integer(), n.is_integer) << x;
    }

    const RR large("1e999999999999999999");
    ASSERT_TRUE(large.is_integer());
    ASSERT_THROW(large.trunc(), RR::SizeError);
    ASSERT_THROW(large.floor(), RR::SizeError);
}

TEST(YMP_RRTest, doubles)
{
    ASSERT_EQ(RR(0.).to_string(), "0");
    ASSERT_EQ(RR(-0.).to_string(), "0");
    ASSERT_EQ(RR(1.), RR(1));
    ASSERT_EQ(RR(-0.375), RR("-0.375"));
    ASSERT_EQ(RR(0.1),
              RR("0.1000000000000000055511151231257827021181583404541015625"));
    ASSERT_EQ(RR(1e22), RR(1, 22));

    constexpr double inf = std::numeric_limits<double>::infinity();
    constexpr double nan = std::numeric_limits<double>::quiet_NaN();
    constexpr double max = std::numeric_limits<double>::max();
    constexpr double min = std::numeric_limits<double>::denorm_min();

    ASSERT_THROW(RR{inf}, std::domain_error);
    ASSERT_THROW(RR{-inf}, std::domain_error);
    ASSERT_THROW(RR{nan}, std::domain_error);

    for (const double x : {0., 1., -1., 0.1, 1. / 3, 1e22, 1e23, max, -max, min,
                           -min, 2.2250738585072014e-308})
        ASSERT_EQ(RR(x).to_double(), x);

    ASSERT_EQ(RR("1e309").to_double(), inf);
    ASSERT_EQ(RR("-1e999999999999999999").to_double(), -inf);
    ASSERT_EQ(RR("1e-999999999999999999").to_double(), 0.);

    ASSERT_FALSE(std::signbit(RR("-1e-400").to_double()));
    ASSERT_FALSE(std::signbit(RR("-1e-330").to_double()));

    // below, at and above the middle between neighbouring doubles. The one of
    // the second pair has 768 digits, more than any other
    const double normal = std::numeric_limits<double>::min();
    const struct {
        double lower;
        double upper;
        double middle;
    } neighbours[] = {{1, 1 + std::numeric_limits<double>::epsilon(), 1},
                      {2 * normal - min, 2 * normal, 2 * normal},
                      {normal - min, normal, normal},
                      {0, min, 0},
                      {min, 2 * min, 2 * min}};

    for (const auto& n : neighbours) {
        const RR middle =
            mul(add(RR(n.lower), RR(n.upper), 1000), RR(0.5), 1000);

        for (const int exponent : {-1080, -1200, -5000}) {
            const RR little(1, exponent);
            const RR above = add(middle, little, 6000);
            const RR below = sub(middle, little, 6000);
            ASSERT_EQ(above.to_double(), n.upper) << n.lower;
            ASSERT_EQ(below.to_double(), n.lower) << n.lower;
            ASSERT_EQ(sub(RR(), above, 6000).to_double(), -n.upper) << n.lower;
        }

        ASSERT_EQ(middle.to_double(), n.middle) << n.lower;

        // there is no -0
        const double negative = sub(RR(), middle, 1000).to_double();
        ASSERT_EQ(negative, -n.middle) << n.lower;
        ASSERT_EQ(std::signbit(negative), n.middle != 0) << n.lower;

        // the same value with many zeros
        ZZ m(middle.mantissa());
        m *= power_of_10(1000);
        ASSERT_EQ(RR(m, middle.exponent() - 1000).to_double(), n.middle);
    }

    // the largest double, and half of the distance to the next one
    const RR limit = add(RR(max), RR(std::ldexp(1., 970)), 1000);
    ASSERT_EQ(limit.to_double(), inf);
    ASSERT_EQ(sub(limit, RR(1, -100), 1000).to_double(), max);

    // random bits
    test::Numbers numbers;
    for (int i = 0; i < 20000; ++i) {
        const double y =
            std::ldexp(static_cast<double>(numbers.random()) * 4294967296. +
                           static_cast<double>(numbers.random()),
                       static_cast<int>(numbers.random() / 16 % 2100) - 1130);
        if (!std::isfinite(y))
            continue;
        ASSERT_EQ(RR(y).to_double(), y);

        // 17 digits are enough for a double
        RR z(y);
        z.round(17);
        ASSERT_EQ(z.to_double(), y);
    }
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
        return x.to_string();
    };

    ASSERT_EQ(rounded("12345", 5), "12345");
    ASSERT_EQ(rounded("12345", 9), "12345");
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
    ASSERT_EQ(x.to_string(), "125e-2");
    x.neg();
    ASSERT_EQ(x.to_string(), "-125e-2");
    x.abs();
    ASSERT_EQ(x.to_string(), "125e-2");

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
            ASSERT_EQ(a <=> b, &a <=> &b) << a << " " << b;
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

    ASSERT_EQ(div(rr("1"), rr("3"), 10).to_string(), "3333333333e-10");
    ASSERT_EQ(div(rr("2"), rr("3"), 10).to_string(), "6666666667e-10");
    ASSERT_EQ(div(rr("-2"), rr("3"), 1).to_string(), "-7e-1");
    ASSERT_EQ(mul(rr("99"), rr("99"), 1).to_string(), "1e4");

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
            FAIL() << a << " " << b << " " << digits;
    }
}
