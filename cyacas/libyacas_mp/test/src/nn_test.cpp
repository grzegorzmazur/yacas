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

#include "yacas/mp/zz.hpp"

#include "test_numbers.hpp"

#include <gtest/gtest.h>

using namespace yacas::mp;

TEST(YMP_NNTest, construction)
{
    ASSERT_TRUE(NN("0").is_zero());
    ASSERT_EQ(NN("123"), NN(123u));
    ASSERT_EQ(NN(" 123"), NN(123u));
    ASSERT_EQ(NN("FF", 16), NN("255"));
    ASSERT_EQ(NN("ff", 16), NN("255"));
    ASSERT_EQ(NN("deadbeef", 16), NN("3735928559"));
    ASSERT_THROW(NN(""), NN::ParseError);
    ASSERT_THROW(NN(" "), NN::ParseError);
    ASSERT_THROW(NN("deadbeef", 15), NN::ParseError);

    ASSERT_EQ(NN(std::vector<NN::Limb>{}), NN(0u));
    ASSERT_EQ(NN(std::vector<NN::Limb>{3}), NN(3u));
    ASSERT_EQ(NN(std::vector<NN::Limb>{3, 1, 1}), NN("18446744078004518915"));
    ASSERT_EQ(NN(std::vector<NN::Limb>{3, 0, 0}), NN(3u));
}

// a copy of zero has room for as many limbs as any other number
TEST(YMP_NNTest, copy_of_zero)
{
    const NN zero;
    NN a(zero);
    a += 1u;
    for (int i = 0; i < 100; ++i) {
        a += 4294967295u;
        a *= 2u;
    }

    // a = (2^32 - 1) * (2^101 - 2) + 2^100
    NN c(1u);
    c <<= 101;
    c -= 2u;
    c *= 4294967295u;
    NN d(1u);
    d <<= 100;
    c += d;
    ASSERT_EQ(a, c);
}

TEST(YMP_NNTest, moved_from)
{
    NN a("340282366920938463463374607431768211456");
    const NN b(std::move(a));
    ASSERT_EQ(b, NN("340282366920938463463374607431768211456"));

    // the number is still a number
    a = NN(5u);
    ASSERT_EQ(a, NN(5u));

    NN c("340282366920938463463374607431768211456");
    const NN d(std::move(c));
    c.clear();
    c += 7u;
    ASSERT_EQ(c, NN(7u));
}

TEST(YMP_NNTest, is_zero)
{
    ASSERT_TRUE(NN(0u).is_zero());
    ASSERT_FALSE(NN(1u).is_zero());
    ASSERT_FALSE(NN("4294967296").is_zero());
}

TEST(YMP_NNTest, comparison)
{
    ASSERT_TRUE(NN("735") == NN(735u));
    ASSERT_TRUE(NN("736") != NN("735"));
    ASSERT_TRUE(NN("736") > NN("735"));
    ASSERT_TRUE(NN("736") >= NN("735"));

    for (const NN::Limb i : {0u, 1u, 7u, 4294967295u})
        for (const NN::Limb j : {0u, 1u, 7u, 4294967295u}) {
            ASSERT_EQ(NN(i) == j, i == j);
            ASSERT_EQ(NN(i) != j, i != j);
            ASSERT_EQ(NN(i) < j, i < j);
            ASSERT_EQ(NN(i) > j, i > j);
        }
    ASSERT_TRUE(NN("4294967296") != 0u);
    ASSERT_TRUE(NN("4294967296") > 4294967295u);
}

TEST(YMP_NNTest, parity)
{
    ASSERT_TRUE(NN(0u).is_even());
    ASSERT_FALSE(NN(1u).is_even());
    ASSERT_TRUE(NN(2u).is_even());
    ASSERT_FALSE(NN(3u).is_even());
}

TEST(YMP_NNTest, to_string)
{
    ASSERT_EQ(NN(0u).to_string(10), "0");
    ASSERT_EQ(NN(1u).to_string(10), "1");
    ASSERT_EQ(NN(2u).to_string(10), "2");
    ASSERT_EQ(NN("18446744073709551616").to_string(), "18446744073709551616");

    ASSERT_EQ(
        NN("121932631356500531591068431703703700581771069347203169112635269")
            .to_string(),
        "121932631356500531591068431703703700581771069347203169112635269");

    ASSERT_EQ(NN("3735928559").to_string(16), "deadbeef");

    ASSERT_EQ(
        NN("121932631356500531591068431703703700581771069347203169112635269")
            .to_string(),
        "121932631356500531591068431703703700581771069347203169112635269");
}

TEST(YMP_NNTest, io)
{
    std::ostringstream os;

    os << std::hex << NN("3735928559");
    ASSERT_EQ(os.str(), "deadbeef");
    os.str("");
    os.clear();
    os << std::oct << NN("3735928559");
    ASSERT_EQ(os.str(), "33653337357");
}

TEST(YMP_NNTest, parse)
{
    ASSERT_EQ(NN("zZ", 36), NN(1295u));
    ASSERT_EQ(NN("\t 123\r\n"), NN(123u));
    for (const char* s : {"12 34", "12.5", "-5", "+5", "12-", "1a", "a", "12\xc3\xa9", "\xc3\xa9", "@", "[", "/", ":"})
        ASSERT_THROW(NN{std::string_view(s)}, NN::ParseError) << s;
    ASSERT_THROW(NN("12 zz", 16), NN::ParseError);
}

TEST(YMP_NNTest, single_bits)
{
    NN a;
    ASSERT_FALSE(a.test(0));
    ASSERT_FALSE(a.test(1000));

    // also above the number
    a.set(100);
    ASSERT_EQ(a, NN("1267650600228229401496703205376"));
    a.set(31);
    ASSERT_EQ(a, NN("1267650600228229401498850689024"));
    a.set(31);
    ASSERT_EQ(a, NN("1267650600228229401498850689024"));

    for (const unsigned long bit : {0, 30, 31, 32, 99, 100, 101, 127, 128, 1000})
        ASSERT_EQ(a.test(bit), bit == 31 || bit == 100) << bit;

    a.clear(1000);
    a.clear(99);
    ASSERT_EQ(a, NN("1267650600228229401498850689024"));

    // no zeros stay at the top
    a.clear(100);
    ASSERT_EQ(a, NN(2147483648u));
    a.clear(31);
    ASSERT_TRUE(a.is_zero());
    ASSERT_EQ(a, NN::ZERO);
}

// a linear congruential generator, always with the same numbers
struct TestEngine {
    typedef std::uint32_t result_type;

    static constexpr result_type min() { return 0; }
    static constexpr result_type max() { return 4294967295u; }

    result_type operator()()
    {
        state = state * 6364136223846793005u + 1442695040888963407u;
        return static_cast<result_type>(state >> 32);
    }

    std::uint64_t state = 1;
};

TEST(YMP_NNTest, random)
{
    TestEngine engine;

    ASSERT_TRUE(NN(0, engine).is_zero());

    for (const unsigned no_bits : {1, 2, 31, 32, 33, 63, 64, 65, 100}) {
        // each bit is set in about half of the numbers, and none above
        std::vector<unsigned> counts(no_bits + 64, 0);
        for (unsigned i = 0; i < 1000; ++i) {
            const NN a(no_bits, engine);
            for (unsigned j = 0; j < counts.size(); ++j)
                counts[j] += a.test(j);
        }
        for (unsigned j = 0; j < no_bits; ++j) {
            ASSERT_GT(counts[j], 350u) << no_bits << ", " << j;
            ASSERT_LT(counts[j], 650u) << no_bits << ", " << j;
        }
        for (unsigned j = no_bits; j < counts.size(); ++j)
            ASSERT_EQ(counts[j], 0u) << no_bits << ", " << j;
    }
}

TEST(YMP_NNTest, shift)
{
    NN a;

    a = NN(5);
    a <<= 1;
    ASSERT_EQ(a, NN(10));

    a = NN(5);
    a >>= 1;
    ASSERT_EQ(a, NN(2));

    a = NN("121932631356500531591068431703703700581771069347203169112635268");
    a >>= 1;
    ASSERT_EQ(
        a,
        NN("60966315678250265795534215851851850290885534673601584556317634"));
    a <<= 37;
    ASSERT_EQ(
        a,
        NN("8379146623862302403044060157846671297166126665682970886501213062979125248"));
    a >>= 32;
    ASSERT_EQ(
        a,
        NN("1950922101704008505457094907259259209308337109555250705802164288"));

    // shifting zero left must stay a normalized zero
    a = NN(0u);
    a <<= 64;
    ASSERT_TRUE(a.is_zero());
    ASSERT_EQ(a, NN(0u));

    // shifting right by more limbs than the number has gives zero
    a = NN(1u);
    a >>= 100000;
    ASSERT_TRUE(a.is_zero());
    a = NN("8379146623862302403044060157846671297166126665682970886501213062979125248");
    a >>= 1000;
    ASSERT_TRUE(a.is_zero());
}

// a limb 0xFFFFFFFF of the second operand with a carry or borrow coming in
// from the limb below: the carry or borrow must not be lost (#601)
TEST(YMP_NNTest, add_sub_carry)
{
    NN a("18446744073709551615"); // 2^64 - 1
    a += NN("18446744069414584321"); // 2^64 - 2^32 + 1
    ASSERT_EQ(a, NN("36893488143124135936"));

    a = NN("115292150460684697600");
    a -= NN("110680464442257309396");
    ASSERT_EQ(a, NN("4611686018427388204"));

    a = NN("36893488143124135936");
    a -= NN("18446744069414584321");
    ASSERT_EQ(a, NN("18446744073709551615"));

    a = NN("21267647932558653966460912964485513216");
    a %= NN("9223372036854775783");
    ASSERT_EQ(a, NN("2305843009213694102"));
}

// a quotient digit estimated from A's two leading limbs when the upper one
// was dropped as zero (#601)
TEST(YMP_NNTest, div_rem_estimate)
{
    NN a("340282366841710300976780385948788588545");
    a /= NN(1u);
    ASSERT_EQ(a, NN("340282366841710300976780385948788588545"));

    a = NN("340282366841710300976780385948788588545");
    a %= NN(1u);
    ASSERT_TRUE(a.is_zero());
}

// digit by digit
static std::string slow_to_string(NN a, unsigned base)
{
    std::string s;
    while (!a.is_zero()) {
        NN r(a);
        r %= base;
        a /= base;
        s += "0123456789abcdefghijklmnopqrstuvwxyz"[r.to_unsigned()];
    }
    return s.empty() ? "0" : std::string(s.rbegin(), s.rend());
}

TEST(YMP_NNTest, text_in_all_bases)
{
    test::Numbers numbers;

    // the lowest possible thresholds, so that all numbers are split
    const test::Threshold t1(NN::TO_STRING_DC_THRESHOLD, 1);
    const test::Threshold t2(NN::PARSE_DC_THRESHOLD, 1);

    for (unsigned base = 2; base <= 36; ++base) {
        for (unsigned n = 0; n <= 12; ++n) {
            const NN a(numbers(n));
            const std::string s(slow_to_string(a, base));
            ASSERT_EQ(a.to_string(base), s) << base;
            ASSERT_EQ(NN(s, base), a) << base;
            ASSERT_EQ(NN("000000000000000000000" + s, base), a) << base;
        }

        // powers of the base, and the numbers before them, which have as many
        // digits as possible
        for (unsigned n = 0; n <= 80; ++n) {
            NN a(base);
            a.pow(n);
            const std::string zeros(n, '0');
            ASSERT_EQ(a.to_string(base), "1" + zeros) << base;
            ASSERT_EQ(NN("1" + zeros, base), a) << base;
        }
    }
}

TEST(YMP_NNTest, long_text)
{
    test::Numbers numbers;

    for (const unsigned n : {23u, 24u, 25u, 150u, 160u, 1000u, 3000u}) {
        const NN a(numbers(n));
        for (const unsigned base : {10u, 7u, 16u, 36u}) {
            std::string s;
            {
                const test::Threshold never(NN::TO_STRING_DC_THRESHOLD, 4294967295u);
                s = a.to_string(base);
            }
            ASSERT_EQ(a.to_string(base), s);
            ASSERT_EQ(NN(s, base), a);
        }
    }
}

TEST(YMP_NNTest, sqr)
{
    NN a;

    a.sqr();
    ASSERT_EQ(a, NN::ZERO);

    a = NN(5);
    a.sqr();
    ASSERT_EQ(a, NN("25"));

    a = NN("1562953088685537097059913193583733507649747348170814625952201");
    a.sqr();
    ASSERT_EQ(
        a,
        NN("2442822357431660390046655205292608987306861461763843847861569410791"
           "671541750358984338534812651100785465086339385936744401"));

    a = NN("1667703557600363725046376676090748681843605861855768202333970544912"
           "5918899");
    a.sqr();
    ASSERT_EQ(a,
              NN("2781235156032909688867661347708318236031357056471990889749656"
                 "8874577914400268908763247285607086599717046124954345677502282"
                 "2347627260616871125372201"));
    a.sqr();
    ASSERT_EQ(a,
              NN("7735268993153403503304606191118795696610949078309176540718091"
                 "8697187558629814838215212696461020230376125043081229650956490"
                 "7199281643513660336004802212689814512583461474131759251703924"
                 "1448510014854449620623685195394076123932122239019841816567816"
                 "5748977200849860077295483412916485724330783584401"));

    a = NN("43298432840974328947183271491541079320475403764598753914325843075329"
           "85041258796438702654310726508743652874365432087655736345012364756043"
           "81753408315620873167430821540810560872643218756743810564783105825648"
           "74056087436587431065731486504375673456743053247885032856087432065310"
           "87564398204357520436574325863520007434365308725624380653765208734132"
           "46475659873589327902573743285932585467423285984375932575852094237923"
           "579328");

    a.sqr();
    ASSERT_EQ(a,
              NN("187475428648436429856831489259327536436520448042946087510189029"
                 "508938780965513552632980143411535002947654949460620663344635790"
                 "556377422365029345765733894771796962944560922729298314258140552"
                 "929369408117002607439027128831914911354137217799235321698085404"
                 "005442143761335597185337908611893721164171813516683980879772274"
                 "862485082671460833262731384783122158289313793496453424229418477"
                 "994889974902044275544841799735966023054440842435704344714181994"
                 "613927594359524428405377856257194202888469364705167511792141640"
                 "532726328300226911110011094535694877421493842649850484322056237"
                 "900295096809510203923061353581327350260262295074165065947916753"
                 "169818423862934362386660760025589538715872105323918909971201848"
                 "819723597348997720621263653492740044130493923227011660433942814"
                 "829917409985490369529307633336067725045689754286184615455264247"
                 "108931584"));

    NN b{a};
    a.sqr();
    b *= b;
    ASSERT_EQ(a, b);
    a.sqr();
    b *= b;
    ASSERT_EQ(a, b);
}

// squares are put together from the squares of parts of the number, some of
// which are zero here
TEST(YMP_NNTest, sqr_zero_limbs)
{
    for (const unsigned limbs : {31, 32, 33, 47, 48, 49, 50, 64, 100, 150, 300}) {
        for (const unsigned zeros : {1u, limbs / 3, limbs / 2, 2 * limbs / 3, limbs - 1}) {
            for (const char* digits : {"1", "4294967295", "123456789012345678901234567890"}) {
                // ones above the zeros, and the digits at the very top
                NN a(1u);
                a <<= 32 * (limbs - zeros);
                a -= 1;
                NN top(digits);
                top <<= 32 * (limbs - zeros);
                a += top;
                a <<= 32 * zeros;

                NN b(a);
                b.sqr();
                NN c(a);
                c *= a;
                ASSERT_EQ(b, c) << limbs << " limbs, " << zeros << " zeros";

                // the same with nothing but zeros below the top
                top <<= 32 * zeros;
                b = top;
                b.sqr();
                c = top;
                c *= top;
                ASSERT_EQ(b, c) << limbs << " limbs, zeros below the top";
            }
        }
    }
}

TEST(YMP_NNTest, mul)
{
    NN a(10);
    a *= 10;
    ASSERT_EQ(a, NN(100));
    a *= 10;
    ASSERT_EQ(a, NN(1000));
    a *= 10;
    ASSERT_EQ(a, NN(10000));
    a *= 100;
    ASSERT_EQ(a, NN(1000000));
    a *= 100;
    ASSERT_EQ(a, NN(100000000));
    a *= 100;
    ASSERT_EQ(a, NN("10000000000"));
    a *= 100;
    ASSERT_EQ(a, NN("1000000000000"));
    a *= 100;
    ASSERT_EQ(a, NN("100000000000000"));
    a *= 753;
    ASSERT_EQ(a, NN("75300000000000000"));
    NN b(10);
    a *= b;
    ASSERT_EQ(a, NN("753000000000000000"));

    NN x("4294967296");
    NN y("4294967296");
    x *= y;
    ASSERT_EQ(x, NN("18446744073709551616"));

    x = NN("123456789123456789123456789");
    y = NN("987654321987654321987654321987654321");
    x *= y;
    ASSERT_EQ(
        x,
        NN("121932631356500531591068431703703700581771069347203169112635269"));
}

TEST(YMP_NNTest, pow)
{
    NN a("1234567890123456789");

    a.pow(7);
    ASSERT_EQ(
        a,
        NN("4371241899268725428364208289519510588539212553598950486912858825153"
           "547618526426094549436384682321156604105518810510686881926429"));

    for (const unsigned n : {1000, 2048, 3000, 10000}) {
        for (const unsigned base : {2u, 6u, 10u, 12u, 4294967295u}) {
            NN b(base);
            b.pow(n);
            NN c(1u);
            for (unsigned i = 0; i < n; ++i)
                c *= base;
            ASSERT_EQ(b, c) << base << "^" << n;
        }
    }

    for (const NN& base : {NN::ZERO, NN::ONE, NN(3u), a}) {
        NN c(1u);
        for (unsigned n = 0; n < 40; ++n) {
            NN b(base);
            b.pow(n);
            ASSERT_EQ(b, c) << base << "^" << n;
            c *= base;
        }
    }
}

// long numbers are split at a power of the base
TEST(YMP_NNTest, to_string_long)
{
    for (const unsigned n : {4000, 4100, 5000, 20000}) {
        NN a(1u);
        for (unsigned i = 0; i < n; ++i)
            a *= 10;
        ASSERT_EQ(a.to_string(), "1" + std::string(n, '0'));
        a -= 1;
        ASSERT_EQ(a.to_string(), std::string(n, '9'));

        a = NN(1u);
        a <<= 4 * n;
        ASSERT_EQ(a.to_string(16), "1" + std::string(n, '0'));
        a -= 1;
        ASSERT_EQ(a.to_string(16), std::string(n, 'f'));
    }
}

static void check_product(const NN& a, const NN& b)
{
    NN expected(a);
    {
        const test::Threshold schoolbook(NN::MUL_TOOM22_THRESHOLD, 4294967295u);
        expected *= b;
    }

    NN c(a);
    c *= b;
    ASSERT_EQ(c, expected);
}

TEST(YMP_NNTest, products_of_all_algorithms)
{
    test::Numbers numbers;

    // all combinations of lengths, with the lowest possible threshold
    {
        const test::Threshold t(NN::MUL_TOOM22_THRESHOLD, 2);
        for (unsigned m = 0; m <= 30; ++m)
            for (unsigned n = 0; n <= 30; ++n)
                check_product(numbers(m), numbers(n));
    }

    for (const unsigned m : {63u, 64u, 65u, 127u, 128u, 129u, 500u, 1000u})
        for (const unsigned n : {1u, 63u, 64u, 65u, 250u, 1000u})
            check_product(numbers(m), numbers(n));

    // both factors are the same object
    const test::Threshold t(NN::MUL_TOOM22_THRESHOLD, 2);
    NN a(numbers(20));
    const NN b(a);
    NN c(a);
    c *= b;
    const NN& same = a;
    a *= same;
    ASSERT_EQ(a, c);
}

TEST(YMP_NNTest, div_rem)
{
    NN a(123);

    ASSERT_THROW(a /= 0, std::domain_error);
    ASSERT_EQ(a /= 1, NN(123));
    ASSERT_EQ(a /= 123, NN::ONE);
    a = NN("123");
    ASSERT_EQ(a /= 10, NN(12));
    ASSERT_EQ(a /= 6, NN(2));

    a = NN("12314324325435664576576568787687576435342431432545345");
    a /= 743;
    ASSERT_EQ(a, NN("16573787786589050574127279660413965592654685642725"));
    a = NN(123);

    ASSERT_THROW(a /= NN::ZERO, std::domain_error);
    ASSERT_EQ((a /= NN(1)), NN(123));
    ASSERT_EQ((a /= NN(123)), NN::ONE);
    a = NN("123");
    ASSERT_EQ((a /= NN(10)), NN(12));
    ASSERT_EQ((a /= NN(6)), NN(2));
    a = NN("1125899906842624");
    NN b("562949953421312");
    a /= b;
    ASSERT_EQ(a, NN::TWO);
    a = NN("79228162514264337593543950335");
    b = NN("39614081257132168796771975168");
    a /= b;
    ASSERT_EQ(a, NN::ONE);
    a = NN("79228162514264337593543950336");
    b = NN("39614081257132168796771975168");
    a /= b;
    ASSERT_EQ(a, NN::TWO);
    a = NN("12314324325435664576576568787687576435342431432545345");
    b = NN("42345346452431432543645634543455434");
    a /= b;
    ASSERT_EQ(a, NN("290807027385380782"));

    a = NN(1);
    for (int i = 1; i <= 20; ++i)
        a *= NN(i);
    b = NN(1);
    for (int i = 1; i <= 10; ++i)
        b *= NN(i);
    a /= b;
    ASSERT_EQ(a, NN("670442572800"));

    a = NN(1);
    for (int i = 1; i <= 50; ++i)
        a *= NN(i);
    b = NN(1);
    for (int i = 1; i <= 40; ++i)
        b *= NN(i);
    a /= b;
    ASSERT_EQ(a, NN("37276043023296000"));

    a = NN(1);
    for (int i = 1; i <= 100; ++i)
        a *= NN(i);
    b = NN(1);
    for (int i = 1; i <= 90; ++i)
        b *= NN(i);
    a /= b;
    ASSERT_EQ(a, NN("62815650955529472000"));

    a = NN(1);
    for (int i = 1; i <= 150; ++i)
        a *= NN(i);
    b = NN(1);
    for (int i = 1; i <= 140; ++i)
        b *= NN(i);
    a /= b;
    ASSERT_EQ(a, NN("4244078637389118528000"));

    a = NN(1);
    for (int i = 1; i <= 180; ++i)
        a *= NN(i);

    ASSERT_EQ(
        a,
        NN("2008960624991342996569513368984668389175403407988677779404353351600"
           "4486095339598094118013811209730973563159410103739960967103213218633"
           "1495273609598531966730972945653558819806475064353856858157445040809"
           "2095603584633196446648911142564300178241417967538181923386423026933"
           "27818731986039603200000000000000000000000000000000000000000000"));

    b = NN(1);
    for (int i = 1; i <= 170; ++i)
        b *= NN(i);

    ASSERT_EQ(
        b,
        NN("7257415615307998967396728211129263114716991681296451376543577798900"
           "5618434017061578523507492426174595114909912378385207766660225654427"
           "5302532890077320751090240043028005829560396661259965825710439855829"
           "4257568966313439612262571094946806711205568880457193340212661452800"
           "000000000000000000000000000000000000000"));

    a /= b;
    ASSERT_EQ(a, NN("27681487894311318144000"));

    a = NN("1234567890123456789");
    b = NN("987654321");
    a /= b;
    ASSERT_EQ(a, NN("1249999988"));

    a = NN("281512773099640599001078059567905818350");
    b = NN("72873402435871630350805926803788103957");

    a /= b;
    ASSERT_EQ(a, NN("3"));

    a = NN("123456789012345678901234567890123456789012345678901234567890123456"
           "789012345678901234567890123456789012345678901234567890123456789012"
           "345678901234567890123456789012345678901234567890123456789012345678"
           "901234567890123456789012345678901234567890123456789012345678901234"
           "567890123456789012345678901234567890123456789012345678901234567890"
           "123456789012345678901234567890123456789012345678901234567890123456"
           "789012345678901234567890123456789012345678901234567890123456789012"
           "345678901234567890123456789012345678901234567890123456789012345678"
           "901234567890123456789012345678901234567890123456789012345678901234"
           "567890123456789012345678901234567890123456789012345678901234567890"
           "123456789012345678901234567890123456789012345678901234567890123456"
           "789012345678901234567890123456789012345678901234567890123456789012"
           "345678901234567890123456789012345678901234567890123456789012345678"
           "901234567890123456789012345678901234567890123456789012345678901234"
           "567890123456789012345678901234567890123456789012345678901234567890"
           "123456789012345678901234567890123456789012345678901234567890123456"
           "789012345678901234567890123456789012345678901234567890123456789012"
           "345678901234567890123456789012345678901234567890123456789012345678"
           "901234567890123456789012345678901234567890123456789012345678901234"
           "567890123456789012345678901234567890123456789012345678901234567890"
           "123456789012345678901234567890123456789012345678901234567890123456"
           "789012345678901234567890123456789012345678901234567890123456789012"
           "345678901234567890123456789012345678901234567890123456789012345678"
           "901234567890123456789012345678901234567890123456789012345678901234"
           "567890123456789012345678901234567890123456789012345678901234567890"
           "123456789012345678901234567890123456789012345678901234567890123456"
           "789012345678901234567890123456789012345678901234567890123456789012"
           "345678901234567890123456789012345678901234567890123456789012345678"
           "901234567890123456789012345678901234567890123456789012345678901234"
           "5678901234567890123456789012345678901234567890123456789012345678"
           "9");
    b = NN(
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "1234567890123456789012345678901234567890123456789012345678901234567890"
        "123456789");

    a /= b;

    ASSERT_EQ(a,
              NN("1000000000000000000000000000000000000000000000000000000000000"
                 "00000000000000000000"));

    a = NN("340282366920938463463374607431768211456");
    b = NN("4");
    a /= b;
    ASSERT_EQ(a, NN("85070591730234615865843651857942052864"));
    a = NN(3);
    ASSERT_THROW(a %= 0, std::domain_error);
    a %= NN(2);
    ASSERT_EQ(a, NN("1"));

    a = NN("12314324325435664576576568787687576435342431432545345");
    a %= 743;
    ASSERT_EQ(a, NN(670));

    a = NN("1234567890123456789");
    b = NN("987654321");
    a %= b;
    ASSERT_EQ(a, NN("725308641"));

    a = NN("2618461302565558051873150214470675720371752830764642155368330885104190000");
    b = NN("141326557078049505524642968688");
    a /= b;
    ASSERT_EQ(a, NN("18527737155016642260898961793617744820333125"));
}

static void check_quotient(const NN& a, const NN& b)
{
    NN q(a);
    q /= b;
    NN r(a);
    r %= b;
    ASSERT_LT(r, b);

    NN t(a);
    ASSERT_EQ(t.div_rem(b), r);
    ASSERT_EQ(t, q);

    q *= b;
    q += r;
    ASSERT_EQ(q, a);
}

TEST(YMP_NNTest, quotient_and_remainder)
{
    NN a("1234567890123456789");
    ASSERT_EQ(a.div_rem(NN(987654321u)), NN(725308641u));
    ASSERT_EQ(a, NN(1249999988u));

    a = NN("1234567890123456789");
    ASSERT_EQ(a.div_rem(987654321u), 725308641u);
    ASSERT_EQ(a, NN(1249999988u));

    // less than the divisor
    a = NN(7u);
    const NN b("18446744073709551616");
    ASSERT_EQ(a.div_rem(b), NN(7u));
    ASSERT_TRUE(a.is_zero());
    ASSERT_EQ(a.div_rem(b), NN::ZERO);
    ASSERT_EQ(a.div_rem(3u), 0u);
    ASSERT_TRUE(a.is_zero());

    // by itself
    a = b;
    ASSERT_EQ(a.div_rem(a), NN::ZERO);
    ASSERT_EQ(a, NN::ONE);

    // an error doesn't change the number
    a = b;
    ASSERT_THROW(a.div_rem(NN::ZERO), NN::DivisionByZeroError);
    ASSERT_THROW(a.div_rem(0u), NN::DivisionByZeroError);
    ASSERT_EQ(a, b);
}

// quotients in halves, and in pieces as long as the divisor
TEST(YMP_NNTest, quotients_of_all_algorithms)
{
    test::Numbers numbers;

    auto check = [&](unsigned m, unsigned n) {
        NN b(numbers(n));
        if (b.is_zero())
            b = NN(1u);
        check_quotient(numbers(m), b);

        // the largest remainder, and none
        NN a(numbers(m));
        a *= b;
        check_quotient(a, b);
        a += b;
        a -= 1;
        check_quotient(a, b);
    };

    for (const unsigned threshold : {4u, 7u, 1000u}) {
        const test::Threshold t(NN::DIV_REM_DC_THRESHOLD, threshold);
        for (unsigned m = 0; m <= 40; ++m)
            for (unsigned n = 1; n <= 20; ++n)
                check(m, n);
    }

    for (const unsigned m : {100u, 119u, 120u, 121u, 500u, 2000u})
        for (const unsigned n : {1u, 2u, 59u, 60u, 61u, 200u})
            check(m, n);
}

// The estimated digit is too large by 1 even after the second limb of the
// divisor is considered, so the divisor has to be added back
TEST(YMP_NNTest, div_rem_add_back)
{
    // (2^95 + 3) / (2^93 + 1)
    NN a(1u);
    a <<= 95;
    a += 3;
    NN b(1u);
    b <<= 93;
    b += 1;
    check_quotient(a, b);
    a /= b;
    ASSERT_EQ(a, NN(3u));

    // (32767 * 2^96 + 2^79) / (2^79 + 1)
    a = NN(32767u);
    a <<= 17;
    a += 1;
    a <<= 79;
    b = NN(1u);
    b <<= 79;
    b += 1;
    check_quotient(a, b);
    a /= b;
    ASSERT_EQ(a, NN(4294836224u));
}

TEST(YMP_NNTest, bitwise)
{
    const NN a("1208925819614629174706190"); // 2^80 + 14
    const NN b("18446744073709551627");      // 2^64 + 11

    // operands of different lengths, in both orders
    NN c(a);
    c &= b;
    ASSERT_EQ(c, NN(10u));
    c = b;
    c &= a;
    ASSERT_EQ(c, NN(10u));

    c = a;
    c |= b;
    ASSERT_EQ(c, NN("1208944266358702884257807"));
    c = b;
    c |= a;
    ASSERT_EQ(c, NN("1208944266358702884257807"));

    c = a;
    c ^= b;
    ASSERT_EQ(c, NN("1208944266358702884257797"));
    c = b;
    c ^= a;
    ASSERT_EQ(c, NN("1208944266358702884257797"));

    // the upper limbs cancel
    c ^= b;
    ASSERT_EQ(c, a);

    // with zero, and with itself
    c = a;
    c ^= NN::ZERO;
    ASSERT_EQ(c, a);
    c = NN::ZERO;
    c ^= a;
    ASSERT_EQ(c, a);
    const NN& same = c;
    c ^= same;
    ASSERT_TRUE(c.is_zero());
    c = a;
    c &= same;
    ASSERT_EQ(c, a);
    c |= same;
    ASSERT_EQ(c, a);
    c |= NN::ZERO;
    ASSERT_EQ(c, a);
    c &= NN::ZERO;
    ASSERT_TRUE(c.is_zero());
}

TEST(YMP_NNTest, no_digits)
{
    ASSERT_EQ(NN().no_digits(), 1);
    ASSERT_EQ(NN("1234567890123456789").no_digits(), 19);
    ASSERT_EQ(
        NN("12314324325435664576576568787687576435342431432545345").no_digits(),
        53);
    NN a = NN(10);
    a.pow(93);
    ASSERT_EQ(a.no_digits(), 94);
    a -= 1;
    ASSERT_EQ(a.no_digits(), 93);
}

TEST(YMP_NNTest, gcd)
{
    NN a(6);
    NN b(4);

    NN c;

    c = gcd(a, b);

    ASSERT_EQ(c, NN(2));

    // one limb and more
    const NN p("340282366920938463463374607431768211457");  // 2^128 + 1
    const NN q("18446744073709551617");                     // 2^64 + 1
    auto times = [](NN x, const NN& y) {
        x *= y;
        return x;
    };
    ASSERT_EQ(gcd(times(p, NN(6)), NN(4)), NN(2));
    ASSERT_EQ(gcd(NN(4), times(p, NN(6))), NN(2));
    ASSERT_EQ(gcd(times(p, NN(15)), NN(10)), NN(5));
    ASSERT_EQ(gcd(p, NN(1)), NN(1));
    ASSERT_EQ(gcd(NN(7), NN(7)), NN(7));
    ASSERT_EQ(gcd(NN(0), NN(7)), NN(7));
    ASSERT_EQ(gcd(NN(7), NN(0)), NN(7));
    ASSERT_EQ(gcd(NN(0), p), p);
    ASSERT_EQ(gcd(times(p, q), times(q, NN(3))), q);
}

static NN euclid(NN a, NN b)
{
    while (!b.is_zero()) {
        a %= b;
        std::swap(a, b);
    }
    return a;
}

TEST(YMP_NNTest, gcd_of_long_numbers)
{
    test::Numbers numbers;

    for (unsigned m = 0; m <= 12; ++m) {
        for (unsigned n = 0; n <= 12; ++n) {
            const NN a(numbers(m));
            const NN b(numbers(n));
            ASSERT_EQ(gcd(a, b), euclid(a, b));

            // with a common factor
            const NN c(numbers(1 + (m + n) % 7));
            NN ac(a);
            ac *= c;
            NN bc(b);
            bc *= c;
            ASSERT_EQ(gcd(ac, bc), euclid(ac, bc));
        }
    }

    const NN a(numbers(100));
    const NN b(numbers(70));
    ASSERT_EQ(gcd(a, b), euclid(a, b));
    ASSERT_EQ(gcd(b, a), euclid(a, b));
    ASSERT_EQ(gcd(a, a), a);
    ASSERT_EQ(gcd(a, NN::ZERO), a);
    ASSERT_EQ(gcd(NN::ZERO, a), a);
    ASSERT_EQ(gcd(a, NN::ONE), NN::ONE);
}

// all quotients of Euclid's algorithm are 1
TEST(YMP_NNTest, gcd_of_fibonacci_numbers)
{
    NN a(1u);
    NN b(1u);
    const NN c("340282366920938463463374607431768211507");

    for (int i = 0; i < 500; ++i) {
        NN t(a);
        t += b;
        a = b;
        b = t;

        ASSERT_EQ(gcd(a, b), NN::ONE);

        NN ac(a);
        ac *= c;
        NN bc(b);
        bc *= c;
        ASSERT_EQ(gcd(ac, bc), c);
    }
}
