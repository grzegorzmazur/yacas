// Conversion between yacas expressions and the Rubi engine form; see
// yacas/rubiform.h for the shape of the engine form.

#include "yacas/rubiform.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/numbers.h"
#include "yacas/standard.h"

#include <vector>

#define RESULT aEnvironment.iStack[aStackTop]
#define ARGUMENT(i) aEnvironment.iStack[aStackTop + i]

namespace {

using Args = std::vector<LispPtr>;

class Converter {
public:
    explicit Converter(LispEnvironment& env) :
        env_(env),
        plus_(name("+")), minus_(name("-")), times_(name("*")), divide_(name("/")),
        power_(name("^")), sqrt_(name("Sqrt")), exp_(name("Exp")), fact_(name("!")),
        deriv_(name("Deriv")), complex_(name("Complex")), i_(name("I")),
        Plus_(name("Plus")), Times_(name("Times")), Power_(name("Power")),
        Rational_(name("Rational")), Derivative_(name("Derivative")),
        Factorial_(name("Factorial")), E_(name("E")), varE_(name("Rubi'Var'E"))
    {
    }

    LispPtr to(const LispPtr& e);
    LispPtr from(const LispPtr& e);

private:
    const LispString* name(const char* s) { return env_.HashTable().LookUp(s); }

    // ---------------------------------------------------------- structure

    static const LispString* head(const LispPtr& e)
    {
        LispPtr* sub = e->SubList();
        if (!sub || !*sub)
            return nullptr;
        return (*sub)->String();
    }

    static Args args(const LispPtr& e)
    {
        Args out;
        LispPtr* sub = e->SubList();
        if (sub && *sub)
            for (LispIterator it((*sub)->Nixed()); it.getObj(); ++it)
                out.push_back(*it);
        return out;
    }

    bool is(const LispPtr& e, const LispString* h, std::size_t n) const
    {
        return head(e) == h && args(e).size() == n;
    }

    static bool isAtom(const LispPtr& e) { return e->String() && !e->SubList(); }

    LispPtr atom(const LispString* s) { return LispPtr(LispAtom::New(env_, *s)); }

    LispPtr integer(const char* digits) { return LispPtr(LispAtom::New(env_, digits)); }

    static LispPtr make(const LispPtr& h, const Args& as)
    {
        LispObject* first = h->Copy();
        LispPtr* tail = &first->Nixed();
        for (const LispPtr& a : as) {
            *tail = a->Copy();
            tail = &(*tail)->Nixed();
        }
        return LispPtr(LispSubList::New(first));
    }

    LispPtr make(const LispString* h, const Args& as) { return make(atom(h), as); }

    // ------------------------------------------------------------ numbers

    BigNumber* number(const LispPtr& e) const
    {
        return e->SubList() ? nullptr : e->Number(env_.Precision());
    }

    bool isInt(const LispPtr& e) const
    {
        BigNumber* n = number(e);
        return n && n->IsInt();
    }

    bool isIntValue(const LispPtr& e, int v) const
    {
        BigNumber* n = number(e);
        return n && n->IsInt() && n->Equals(BigNumber(std::to_string(v), env_.BinaryPrecision()));
    }

    // a number, or Rational(p, q)
    bool isRealNumeric(const LispPtr& e) const { return number(e) || is(e, Rational_, 2); }

    // sign of a number or Rational; 0 for anything else
    int sign(const LispPtr& e) const
    {
        if (BigNumber* n = number(e))
            return n->Sign();
        if (is(e, Rational_, 2))
            return sign(args(e)[0]);
        return 0;
    }

    LispPtr negatedNumber(const LispPtr& e)
    {
        BigNumber* n = number(e);
        RefPtr<BigNumber> r(new BigNumber(*n));
        r->Negate(*n);
        return LispPtr(new LispNumber(r.ptr()));
    }

    LispPtr divideInt(const LispPtr& a, BigNumber* b)
    {
        const int prec = env_.BinaryPrecision();
        RefPtr<BigNumber> z(new BigNumber("0", prec));
        z->Precision(prec);
        z->Divide(*number(a), *b, prec);
        return LispPtr(new LispNumber(z.ptr()));
    }

    // p/q for integers p, q with q != 0: an integer or a reduced Rational
    LispPtr rational(const LispPtr& p, const LispPtr& q)
    {
        LispPtr g(GcdInteger(p.ptr(), q.ptr(), env_));
        LispPtr pp = divideInt(p, g->Number(0));
        LispPtr qq = divideInt(q, g->Number(0));
        if (number(qq)->Sign() < 0) {
            pp = negatedNumber(pp);
            qq = negatedNumber(qq);
        }
        if (isIntValue(qq, 1))
            return pp;
        return make(Rational_, {pp, qq});
    }

    // ------------------------------------------------- engine arithmetic

    LispPtr flat(const LispString* h, const Args& as)
    {
        Args out;
        for (const LispPtr& a : as) {
            if (head(a) == h) {
                Args inner = args(a);
                out.insert(out.end(), inner.begin(), inner.end());
            } else {
                out.push_back(a);
            }
        }
        return out.size() == 1 ? out[0] : make(h, out);
    }

    // -e in engine form
    LispPtr negate(const LispPtr& e)
    {
        if (number(e))
            return negatedNumber(e);
        if (is(e, Rational_, 2)) {
            Args pq = args(e);
            return make(Rational_, {negatedNumber(pq[0]), pq[1]});
        }
        if (is(e, complex_, 2)) {
            Args ri = args(e);
            if (isRealNumeric(ri[0]) && isRealNumeric(ri[1]))
                return make(complex_, {negate(ri[0]), negate(ri[1])});
        }
        if (head(e) == Times_) {
            Args fs = args(e);
            if (isRealNumeric(fs[0])) {
                LispPtr c = negate(fs[0]);
                if (isIntValue(c, 1)) {
                    fs.erase(fs.begin());
                    return fs.size() == 1 ? fs[0] : make(Times_, fs);
                }
                fs[0] = c;
                return make(Times_, fs);
            }
            fs.insert(fs.begin(), integer("-1"));
            return make(Times_, fs);
        }
        return make(Times_, {integer("-1"), e});
    }

    // 1/e in engine form
    LispPtr reciprocal(const LispPtr& e)
    {
        if (isInt(e) && sign(e) != 0)
            return rational(integer("1"), e);
        if (is(e, Rational_, 2)) {
            Args pq = args(e);
            return rational(pq[1], pq[0]);
        }
        if (is(e, Power_, 2)) {
            Args be = args(e);
            if (isRealNumeric(be[1]))
                return make(Power_, {be[0], negate(be[1])});
        }
        if (head(e) == Times_) {
            Args fs;
            for (const LispPtr& f : args(e))
                fs.push_back(reciprocal(f));
            return flat(Times_, fs);
        }
        return make(Power_, {e, integer("-1")});
    }

    // Power(b, x) with a negative numeric exponent, written as a denominator
    // when converting back. Not for numeric bases or E, and not for bases
    // that reciprocal() would rewrite (products, powers with a numeric
    // exponent): 1/(a*x) would come back as Times(Power(a,-1), Power(x,-1))
    bool isDenominator(const LispPtr& e) const
    {
        if (!is(e, Power_, 2))
            return false;
        Args be = args(e);
        const LispPtr& b = be[0];
        if (number(b) || is(b, Rational_, 2) || b->String() == E_ || head(b) == Times_)
            return false;
        if (is(b, Power_, 2) && isRealNumeric(args(b)[1]))
            return false;
        return isRealNumeric(be[1]) && sign(be[1]) < 0;
    }

    bool isNegativeTerm(const LispPtr& e) const
    {
        if (head(e) == Times_)
            return sign(args(e)[0]) < 0;
        return sign(e) < 0;
    }

    LispPtr fromTimes(Args fs);

    LispEnvironment& env_;
    const LispString *plus_, *minus_, *times_, *divide_, *power_, *sqrt_, *exp_, *fact_,
        *deriv_, *complex_, *i_;
    const LispString *Plus_, *Times_, *Power_, *Rational_, *Derivative_, *Factorial_, *E_,
        *varE_;
};

LispPtr Converter::to(const LispPtr& e)
{
    if (number(e))
        return e;

    if (isAtom(e)) {
        const LispString* s = e->String();
        if (s == i_)
            return make(complex_, {integer("0"), integer("1")});
        if (s == E_)
            return atom(varE_);
        return e;
    }

    const LispString* h = head(e);
    if (!h) {                                   // a compound head, or ()
        LispPtr* sub = e->SubList();
        if (!sub || !*sub)
            return e;
        Args as;
        for (const LispPtr& a : args(e))
            as.push_back(to(a));
        return make(to(*sub), as);
    }

    Args as = args(e);
    const std::size_t n = as.size();

    if (h == plus_ && n == 1)
        return to(as[0]);
    if (h == plus_ && n == 2)
        return flat(Plus_, {to(as[0]), to(as[1])});
    if (h == minus_ && n == 1)
        return negate(to(as[0]));
    if (h == minus_ && n == 2)
        return flat(Plus_, {to(as[0]), negate(to(as[1]))});
    if (h == times_ && n == 2)
        return flat(Times_, {to(as[0]), to(as[1])});
    if (h == divide_ && n == 2) {
        LispPtr a = to(as[0]);
        LispPtr b = to(as[1]);
        if (isInt(a) && isInt(b) && sign(b) != 0)
            return rational(a, b);
        LispPtr r = (isInt(b) && sign(b) == 0) ? make(Power_, {b, integer("-1")}) : reciprocal(b);
        if (isIntValue(a, 1))
            return r;
        return flat(Times_, {a, r});
    }
    if (h == power_ && n == 2)
        return make(Power_, {to(as[0]), to(as[1])});
    if (h == sqrt_ && n == 1)
        return make(Power_, {to(as[0]), make(Rational_, {integer("1"), integer("2")})});
    if (h == exp_ && n == 1) {
        LispPtr a = to(as[0]);
        if (isIntValue(a, 1))
            return atom(E_);
        return make(Power_, {atom(E_), a});
    }
    if (h == fact_ && n == 1)
        return make(Factorial_, {to(as[0])});
    if (h == deriv_ && (n == 2 || n == 3)) {
        // Deriv(x) f(x) or Deriv(x, n) f(x) for an unknown function f
        const LispPtr& var = as[0];
        const LispPtr& body = as[n - 1];
        const bool orderOk = n == 2 || (isInt(as[1]) && sign(as[1]) > 0);
        if (orderOk && isAtom(var) && !number(var) && head(body) && !number((*body->SubList()))) {
            Args fa = args(body);
            if (fa.size() == 1 && isAtom(fa[0]) && fa[0]->String() == var->String())
                return make(Derivative_, {n == 2 ? integer("1") : as[1],
                                          to(*body->SubList()), to(var)});
        }
    }

    Args cs;
    for (const LispPtr& a : as)
        cs.push_back(to(a));
    return make(atom(h), cs);
}

LispPtr Converter::fromTimes(Args fs)
{
    bool negative = false;
    if (!fs.empty() && sign(fs[0]) < 0) {
        negative = true;
        LispPtr c = negate(fs[0]);
        // drop a 1 from Times(-1, ...), unless a number follows: negate()
        // would put the sign into that number when converting -(...) again
        if (isIntValue(c, 1) && fs.size() > 1 && !isRealNumeric(fs[1]))
            fs.erase(fs.begin());
        else
            fs[0] = c;
    }
    LispPtr acc;
    for (const LispPtr& f : fs) {
        if (isDenominator(f)) {
            Args be = args(f);
            LispPtr d = isIntValue(be[1], -1) ? be[0] : make(Power_, {be[0], negate(be[1])});
            acc = make(divide_, {acc ? acc : integer("1"), from(d)});
        } else {
            LispPtr x = from(f);
            acc = acc ? make(times_, {acc, x}) : x;
        }
    }
    if (!acc)
        acc = integer("1");
    return negative ? make(minus_, {acc}) : acc;
}

LispPtr Converter::from(const LispPtr& e)
{
    if (number(e))
        return e;

    if (isAtom(e)) {
        const LispString* s = e->String();
        if (s == E_)
            return make(exp_, {integer("1")});
        if (s == varE_)
            return atom(E_);
        return e;
    }

    const LispString* h = head(e);
    if (!h) {
        LispPtr* sub = e->SubList();
        if (!sub || !*sub)
            return e;
        Args as;
        for (const LispPtr& a : args(e))
            as.push_back(from(a));
        return make(from(*sub), as);
    }

    Args as = args(e);
    const std::size_t n = as.size();

    if (h == Rational_ && n == 2)
        return make(divide_, {as[0], as[1]});
    if (h == Plus_ && n >= 1) {
        LispPtr acc = from(as[0]);
        for (std::size_t i = 1; i < n; ++i) {
            if (isNegativeTerm(as[i]))
                acc = make(minus_, {acc, from(negate(as[i]))});
            else
                acc = make(plus_, {acc, from(as[i])});
        }
        return acc;
    }
    if (h == Times_ && n >= 1)
        return fromTimes(as);
    if (h == Power_ && n == 2) {
        if (as[0]->String() == E_)
            return make(exp_, {from(as[1])});
        if (is(as[1], Rational_, 2) && isIntValue(args(as[1])[0], 1) && isIntValue(args(as[1])[1], 2))
            return make(sqrt_, {from(as[0])});
        if (isDenominator(e))
            return fromTimes({e});
        return make(power_, {from(as[0]), from(as[1])});
    }
    if (h == Derivative_ && n == 3 && isInt(as[0]) && sign(as[0]) > 0 && isAtom(as[1])
        && !number(as[1]) && isAtom(as[2]) && !number(as[2])) {
        LispPtr var = from(as[2]);
        LispPtr body = make(from(as[1]), {var});
        if (isIntValue(as[0], 1))
            return make(deriv_, {var, body});
        return make(deriv_, {var, as[0], body});
    }
    if (h == Factorial_ && n == 1)
        return make(fact_, {from(as[0])});

    Args cs;
    for (const LispPtr& a : as)
        cs.push_back(from(a));
    return make(atom(h), cs);
}

} // namespace

void ToRubiForm(LispEnvironment& aEnvironment, LispPtr& aResult, const LispPtr& aExpression)
{
    aResult = Converter(aEnvironment).to(aExpression)->Copy();
}

void FromRubiForm(LispEnvironment& aEnvironment, LispPtr& aResult, const LispPtr& aExpression)
{
    aResult = Converter(aEnvironment).from(aExpression)->Copy();
}

void LispToRubiForm(LispEnvironment& aEnvironment, int aStackTop)
{
    LispPtr result;
    ToRubiForm(aEnvironment, result, ARGUMENT(1));
    RESULT = result;
}

void LispFromRubiForm(LispEnvironment& aEnvironment, int aStackTop)
{
    LispPtr result;
    FromRubiForm(aEnvironment, result, ARGUMENT(1));
    RESULT = result;
}
