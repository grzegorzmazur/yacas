/* Implementation of the number classes (the functionality used
 * by yacas any way
 */

#include "yacas/errors.h"
#include "yacas/lisperror.h"
#include "yacas/numbers.h"
#include "yacas/platmath.h"
#include "yacas/standard.h"

#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <limits>
#include <string>
#include <string_view>

namespace {
    using mp::RR;
    using mp::ZZ;

    // Calculate, and turn the exceptions of RR into errors of yacas
    template <class Calculation> auto Checked(Calculation calculation)
    {
        try {
            return calculation();
        } catch (const RR::ExponentError&) {
            throw LispErrGeneric("Number is too large or too small");
        } catch (const RR::SizeError&) {
            throw LispErrGeneric("Number has too many digits");
        }
    }

    ZZ Power(int base, unsigned long exponent)
    {
        ZZ p(base);
        p.pow(static_cast<unsigned>(exponent));
        return p;
    }

    int CalculatePrecision(const std::string& str,
                                  int aBasePrecision,
                                  int aBase,
                                  bool& aIsFloat)
    {
        const char* aString = str.c_str();
        const char* ptr = aString;
        while (*ptr) {
            switch (*ptr) {
            case '.':
                goto FOUND_FLOAT_INDICATOR;
            case 'e':
            case 'E':
            case '@':
                if (aBase <= 10)
                    goto FOUND_FLOAT_INDICATOR;
                break;
            }
            ptr++;
        }
    FOUND_FLOAT_INDICATOR:
        // decide whether the string is an integer or a float
        if (*ptr) {
            // converting to a float
            // estimate the number of bits we need to have
            // find the first significant digit:
            // initial zeros are not significant
            ptr = aString;
            while (*ptr == '.' || *ptr == '-' || *ptr == '0')
                ptr++;
            int digit1 = ptr - aString;
            // find the number of significant base digits (sig_digits)
            // trailing zeros and . *are* significant, do not include them in
            // the sets
            int sig_digits; // = strcspn(aString+digit1, (aBase<=10) ? "-eE@" :
                            // "-@");

            while (*ptr) {
                switch (*ptr) {
                case '@':
                case '-':
                    goto FND_1;
                case 'e':
                case 'E':
                    if (aBase <= 10)
                        goto FND_1;
                }
                ptr++;
            }
        FND_1:
            sig_digits = ptr - (aString + digit1);

            if (sig_digits <= 0) { // this is when we have "0." in various forms
                // the number of digits is the number of trailing 0s after .

                // the string cannot consist of only 0 and -, it must contain at
                // least one of ".eE@" for example, -0000000.000e10 has 4
                // significant digits counting . as one of the digits, so that
                // "0" will have 1 digit
                ptr = aString;
                while (*ptr == '-' || *ptr == '0')
                    ptr++;
                sig_digits = ptr - aString;

                while (*ptr) {
                    switch (*ptr) {
                    case 'e':
                    case 'E':
                    case '@':
                        goto FND_2;
                    }
                    ptr++;
                }
            FND_2:
                sig_digits = ptr - (aString + sig_digits);
            } else { // our number is nonzero
                ptr = aString + digit1;
                while (*ptr && *ptr != '.')
                    ptr++;
                if (*ptr == '.')
                    --sig_digits; // this is when we have "1.000001" where "."
                                  // is not a digit, so need to decrement
            }
            // ok, so we need to represent MAX(aPrecision,sig_digits) digits in
            // base aBase
            aIsFloat = true;
            return (int)digits_to_bits(std::max(aBasePrecision, sig_digits),
                                       aBase);
        } else {
            aIsFloat = false;
            return 0;
        }
    }

    // Write a number in base 10 with this number of digits. They count behind
    // the point for numbers from 1 to 9999.99..., and from the first digit for
    // all others, which are written with an exponent unless there are at most 4
    // zeros behind the point
    std::string DecimalText(const RR& x, std::size_t precision)
    {
        if (x.is_zero())
            return "0";

        ZZ m(x.mantissa());
        m.abs();
        std::string digits = m.to_string();

        // the number is 0.digits times 10^exponent
        RR::Exponent exponent =
            x.exponent() + static_cast<RR::Exponent>(digits.size());

        const auto drop_zeros = [&digits] {
            while (digits.size() > 1 && digits.back() == '0')
                digits.pop_back();
        };
        drop_zeros();

        std::size_t n = precision;
        if (exponent >= 1 && exponent <= 4)
            n += static_cast<std::size_t>(exponent);

        if (digits.size() > n) {
            // digits are cut off, except that 0.99999 doesn't become 0.9999
            const bool up = digits[n] == '9' && digits.size() > n + 1;
            digits.resize(n);

            if (up) {
                while (!digits.empty() && digits.back() == '9')
                    digits.pop_back();

                if (digits.empty()) {
                    digits = "1";
                    ++exponent;
                } else {
                    ++digits.back();
                }
            }
        }

        drop_zeros();

        std::string text(x.is_negative() ? "-" : "");

        if (exponent >= 1 && exponent <= 4) {
            const std::size_t point = static_cast<std::size_t>(exponent);
            if (digits.size() < point)
                digits.resize(point, '0');
            digits.insert(point, ".");
            return text + digits;
        }

        text += "0.";

        if (exponent <= 0 && exponent >= -4)
            return text + std::string(static_cast<std::size_t>(-exponent), '0') +
                   digits;

        return text + digits + "e" + std::to_string(exponent);
    }

    // Write a number in another base, with at most this number of digits behind
    // the point
    std::string TextInBase(const RR& x, unsigned precision, int base)
    {
        // one digit more, for the rounding
        const RR scale(Power(base, precision + 1ul));
        const unsigned all = static_cast<unsigned>(-1);

        ZZ n = Checked([&] { return mul(x, scale, all).trunc(); });
        n.abs();

        ZZ last(n);
        last %= base;
        n /= base;
        if (last == base - 1)
            n += 1;

        std::string digits = n.to_string(base);
        if (digits.size() <= precision)
            digits.insert(0, precision + 1 - digits.size(), '0');
        digits.insert(digits.size() - precision, ".");

        while (digits.back() == '0')
            digits.pop_back();

        if (digits == "0.")
            return "0";

        return (x.is_negative() ? "-" : "") + digits;
    }
}

/* Converting between internal formats and ascii format.
 * It is best done as little as possible. Usually, during calculations,
 * the ascii version of a number will not be required, so only the
 * internal version needs to be stored.
 */

static LispObject* NewInteger(const mp::ZZ& aInteger)
{
    BigNumber* number = new BigNumber(aInteger);
    return new LispNumber(number);
}

LispObject*
GcdInteger(LispObject* int1, LispObject* int2, LispEnvironment& aEnvironment)
{
    BigNumber a(*int1->Number(0));
    BigNumber b(*int2->Number(0));

    if (!a.ToRR().is_integer() || !b.ToRR().is_integer())
        throw LispErrNotInteger();

    a.BecomeInt();
    b.BecomeInt();

    // a and b, not the arguments: those may be floats with integer values
    return NewInteger(mp::gcd(*a._zz, *b._zz));
}

LispObject* ShiftLeft(LispObject* int1,
                      LispObject* int2,
                      LispEnvironment& aEnvironment,
                      int aPrecision)
{
    RefPtr<BigNumber> number =
        new BigNumber("0", aEnvironment.BinaryPrecision());
    int bits = InternalAsciiToInt(*int2->String());
    number->ShiftLeft(*int1->Number(aPrecision), bits);
    return new LispNumber(number.ptr());
}

LispObject* ShiftRight(LispObject* int1,
                       LispObject* int2,
                       LispEnvironment& aEnvironment,
                       int aPrecision)
{
    RefPtr<BigNumber> number =
        new BigNumber("0", aEnvironment.BinaryPrecision());
    int bits = InternalAsciiToInt(*int2->String());
    number->ShiftRight(*int1->Number(aPrecision), bits);
    return new LispNumber(number.ptr());
}

LispObject* ModInteger(LispObject* int1,
                       LispObject* int2,
                       LispEnvironment&,
                       int aPrecision)
{
    // the numbers, and not their text, which is rounded
    BigNumber a(*int1->Number(aPrecision));
    BigNumber b(*int2->Number(aPrecision));

    if (!a.ToRR().is_integer() || !b.ToRR().is_integer())
        throw LispErrNotInteger();

    a.BecomeInt();
    b.BecomeInt();

    if (b._zz->is_zero())
        throw LispErrInvalidArg();

    *a._zz %= *b._zz;

    return NewInteger(*a._zz);
}

LispObject*
LispFactorial(LispObject* int1, LispEnvironment&, int)
{
    const int nr = InternalAsciiToInt(*int1->String());

    if (nr < 0)
        throw LispErrInvalidArg();

    mp::ZZ fac(1);
    for (int i = 2; i <= nr; ++i)
        fac *= i;

    return NewInteger(fac);
}

// The number of decimal digits of results with this precision in bits
static unsigned Digits(int bits)
{
    return static_cast<unsigned>(bits_to_digits(std::max(bits, 1), 10));
}

BigNumber::BigNumber(const std::string& aString, int aBasePrecision, int aBase)
{
    bool isFloat = false;
    iPrecision = CalculatePrecision(aString, aBasePrecision, aBase, isFloat);

    if (!isFloat) {
        Set(ZZ(aString, aBase));
        return;
    }

    if (aBase == 10) {
        Set(Checked([&] { return RR(aString); }));
        return;
    }

    // digits with a point, and an exponent for a power of 10
    std::string_view digits(aString);
    std::string exponent("1e");

    if (const std::size_t e = digits.find_first_of(aBase < 14 ? "eE" : "E");
        e != digits.npos) {
        exponent += digits.substr(e + 1);
        digits = digits.substr(0, e);
    } else {
        exponent += '0';
    }

    std::string integer(digits);
    unsigned long no_places = 0;

    if (const std::size_t point = integer.find('.'); point != integer.npos) {
        integer.erase(point, 1);
        no_places = integer.size() - point;
    }

    const RR number(ZZ(integer, aBase));
    const RR scale(Power(aBase, no_places));
    const unsigned precision = Digits(iPrecision) + GUARD_DIGITS;

    Set(Checked([&] {
        return mul(div(number, scale, precision), RR(exponent), precision);
    }));
}

BigNumber::BigNumber(const mp::ZZ& zz) : iPrecision(0), _zz(new mp::ZZ(zz)) {}

BigNumber::BigNumber(const BigNumber& aOther) :
    RefCount(),
    iPrecision(aOther.iPrecision)
{
    if (aOther._rr)
        _rr.reset(new RR(*aOther._rr));
    else
        _zz.reset(new ZZ(*aOther._zz));
}

BigNumber& BigNumber::operator=(const BigNumber& bn)
{
    if (this == &bn)
        return *this;

    iPrecision = bn.iPrecision;

    if (bn._rr)
        Set(*bn._rr);
    else
        Set(*bn._zz);

    return *this;
}

RR BigNumber::ToRR() const { return _rr ? *_rr : RR(*_zz); }

void BigNumber::Set(const RR& x)
{
    // x may be the number which is replaced
    std::unique_ptr<RR> p(new RR(x));
    _rr.swap(p);
    _zz.reset();
}

void BigNumber::Set(const ZZ& z)
{
    std::unique_ptr<ZZ> p(new ZZ(z));
    _zz.swap(p);
    _rr.reset();
}

/// Export a number to a string in given base to given base digits
void BigNumber::ToString(std::string& aResult,
                         int aBasePrecision,
                         int aBase) const
{
    const unsigned precision = static_cast<unsigned>(std::max(aBasePrecision, 1));

    if (_zz)
        aResult = _zz->to_string(aBase);
    else if (aBase == 10)
        aResult = DecimalText(*_rr, precision);
    else
        aResult = TextInBase(*_rr, precision, aBase);
}

double BigNumber::Double() const
{
    const double x = ToRR().to_double();

    // the result is always finite
    if (std::isinf(x))
        return std::copysign(std::numeric_limits<double>::max(), x);

    return x;
}

void BigNumber::Multiply(const BigNumber& aX,
                         const BigNumber& aY,
                         int aPrecision)
{
    if (aX.IsInt() && aY.IsInt()) {
        ZZ t(*aX._zz);
        t *= *aY._zz;
        Set(t);
        return;
    }

    const unsigned digits =
        Digits(std::max({aPrecision, aX.iPrecision, aY.iPrecision})) +
        GUARD_DIGITS;

    Set(Checked([&] { return mul(aX.ToRR(), aY.ToRR(), digits); }));
}

void BigNumber::Add(const BigNumber& aX, const BigNumber& aY, int aPrecision)
{
    if (aX.IsInt() && aY.IsInt()) {
        ZZ t(*aX._zz);
        t += *aY._zz;
        Set(t);
        return;
    }

    const unsigned digits =
        Digits(std::max({aPrecision, aX.iPrecision, aY.iPrecision})) +
        GUARD_DIGITS;

    Set(Checked([&] { return add(aX.ToRR(), aY.ToRR(), digits); }));
}

void BigNumber::Negate(const BigNumber& aX)
{
    if (aX._zz) {
        ZZ z(*aX._zz);
        z.neg();
        Set(z);
    } else {
        RR x(*aX._rr);
        x.neg();
        Set(x);
    }
}

void BigNumber::Divide(const BigNumber& aX, const BigNumber& aY, int)
{
    if (aY.Sign() == 0)
        throw LispErrInvalidArg();

    if (aX.IsInt() && aY.IsInt()) {
        ZZ t(*aX._zz);
        t /= *aY._zz;
        Set(t);
        return;
    }

    iPrecision = std::max({iPrecision, aX.iPrecision, aY.iPrecision});

    const unsigned digits = Digits(iPrecision) + GUARD_DIGITS;

    Set(Checked([&] { return div(aX.ToRR(), aY.ToRR(), digits); }));
}

void BigNumber::ShiftLeft(const BigNumber& aX, int aNrToShift)
{
    if (this != &aX)
        *this = aX;

    BecomeInt();

    // widen before negating: -INT_MIN does not fit in int
    const auto n =
        static_cast<unsigned>(std::abs(static_cast<long long>(aNrToShift)));
    if (aNrToShift < 0)
        *_zz >>= n;
    else
        *_zz <<= n;
}

void BigNumber::ShiftRight(const BigNumber& aX, int aNrToShift)
{
    if (this != &aX)
        *this = aX;

    BecomeInt();

    // widen before negating: -INT_MIN does not fit in int
    const auto n =
        static_cast<unsigned>(std::abs(static_cast<long long>(aNrToShift)));
    if (aNrToShift < 0)
        *_zz <<= n;
    else
        *_zz >>= n;
}

void BigNumber::BitAnd(const BigNumber& aX, const BigNumber& aY)
{
    BecomeInt();

    BigNumber x(aX);
    x.BecomeInt();
    BigNumber y(aY);
    y.BecomeInt();

    *_zz = *x._zz;
    *_zz &= *y._zz;
}

void BigNumber::BitOr(const BigNumber& aX, const BigNumber& aY)
{
    BecomeInt();

    BigNumber x(aX);
    x.BecomeInt();
    BigNumber y(aY);
    y.BecomeInt();

    *_zz = *x._zz;
    *_zz |= *y._zz;
}

void BigNumber::BitXor(const BigNumber& aX, const BigNumber& aY)
{
    BecomeInt();

    BigNumber x(aX);
    x.BecomeInt();
    BigNumber y(aY);
    y.BecomeInt();

    *_zz = *x._zz;
    *_zz ^= *y._zz;
}

void BigNumber::BitNot(const BigNumber& aX)
{
    BecomeInt();

    BigNumber x(aX);
    x.BecomeInt();

    *_zz = *x._zz;
    _zz->neg();
    _zz->abs();
}

/// Bit count operation: return the number of significant bits if integer,
/// return the binary exponent if float (shortcut for binary logarithm)
// give BitCount as platform integer
signed long BigNumber::BitCount() const
{
    if (Sign() == 0)
        return 0;

    if (_zz)
        return _zz->no_bits();

    // the number of bits of the integer m, which is x * 2^shift cut off
    ZZ m(_rr->mantissa());
    long shift = 0;

    if (_rr->exponent() >= 0) {
        m = Checked([&] { return _rr->trunc(); });
    } else if (_rr->magnitude() < -RR::INTEGER_DIGITS_MAX) {
        throw LispErrGeneric("Number is too large or too small");
    } else {
        const ZZ p(Power(10, static_cast<unsigned long>(-_rr->exponent())));
        shift = std::max(static_cast<long>(p.no_bits()) -
                             static_cast<long>(m.no_bits()) + 1,
                         0l);
        m <<= static_cast<unsigned>(shift);
        m /= p;
    }

    return static_cast<long>(m.no_bits()) - shift;
}

int BigNumber::Sign() const
{
    if (_zz ? _zz->is_zero() : _rr->is_zero())
        return 0;

    return (_zz ? _zz->is_negative() : _rr->is_negative()) ? -1 : 1;
}

void BigNumber::DumpDebugInfo(std::ostream& os) const
{
    if (_zz)
        os << "integer " << *_zz << "\n";
    else
        os << "float " << *_rr << ", " << iPrecision << " bits\n";
}

void BigNumber::Floor(const BigNumber& aX)
{
    if (aX.IsInt())
        *this = aX;
    else
        Set(Checked([&] { return aX._rr->floor(); }));
}

void BigNumber::Precision(int aPrecision)
{
    iPrecision = std::max(aPrecision, 0);
}

// basic object manipulation
bool BigNumber::Equals(const BigNumber& aOther) const
{
    if (IsInt() && aOther.IsInt())
        return *_zz == *aOther._zz;

    if (Sign() != aOther.Sign())
        return false;

    if (Sign() == 0)
        return true;

    // Numbers are stored with more digits than the precision, and the last ones
    // contain rounding errors. So numbers are equal, if the difference is less
    // than half a unit in the last digit of the more precise one. An integer
    // is exact, and takes the precision of the other number.
    int bits = std::max(iPrecision, aOther.iPrecision);
    if (IsInt())
        bits = aOther.iPrecision;
    else if (aOther.IsInt())
        bits = iPrecision;

    RR a = ToRR();
    RR b = aOther.ToRR();
    a.abs();
    b.abs();

    if (a == b)
        return true;

    // Twice the difference, scaled up by the number of digits, is less than the
    // larger of the two numbers. A few digits are enough for the difference
    return Checked([&] {
        const RR difference = a < b ? sub(b, a, GUARD_DIGITS)
                                    : sub(a, b, GUARD_DIGITS);
        const RR scale(2, static_cast<RR::Exponent>(Digits(bits)));
        return mul(difference, scale, GUARD_DIGITS + 1) < (a < b ? b : a);
    });
}

bool BigNumber::IsInt() const { return !!_zz; }

bool BigNumber::IsSmall() const
{
    // what fits into a double
    if (_zz)
        return _zz->no_bits() <= 53;

    return iPrecision <= 53 && std::abs(_rr->magnitude()) < 306;
}

void BigNumber::BecomeInt()
{
    if (_rr)
        Set(Checked([&] { return _rr->trunc(); }));
}

void BigNumber::BecomeFloat(int)
{
    if (_zz)
        Set(RR(*_zz));
}

bool BigNumber::LessThan(const BigNumber& aOther) const
{
    if (IsInt() && aOther.IsInt())
        return *_zz < *aOther._zz;

    return ToRR() < aOther.ToRR();
}
