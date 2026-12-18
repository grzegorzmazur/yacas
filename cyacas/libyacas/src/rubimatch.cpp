// Pattern matching for the Rubi engine; see yacas/rubimatch.h.

#include "yacas/rubimatch.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/numbers.h"
#include "yacas/standard.h"

#define RESULT aEnvironment.iStack[aStackTop]
#define ARGUMENT(i) aEnvironment.iStack[aStackTop + i]

namespace {

using Args = std::vector<LispPtr>;

// head and arguments of a call
Args elements(const LispPtr& e)
{
    Args out;
    if (LispPtr* sub = e->SubList())
        for (LispIterator it(*sub); it.getObj(); ++it)
            out.push_back(*it);
    return out;
}

Args arguments(const LispPtr& e)
{
    Args out = elements(e);
    if (!out.empty())
        out.erase(out.begin());
    return out;
}

// the name of an atomic head, null for a compound head or an atom
const LispString* headName(const LispPtr& e)
{
    const LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return nullptr;
    return (*sub)->String();
}

} // namespace

bool RubiSame(const LispPtr& a, const LispPtr& b)
{
    if (a.ptr() == b.ptr())
        return true;
    LispPtr* sa = a->SubList();
    LispPtr* sb = b->SubList();
    if (!sa || !sb) {
        if (sa || sb)
            return false;
        const LispString* x = a->String();
        const LispString* y = b->String();
        return x == y || (x && y && *x == *y);
    }
    LispIterator ia(*sa);
    LispIterator ib(*sb);
    for (; ia.getObj() && ib.getObj(); ++ia, ++ib)
        if (!RubiSame(*ia, *ib))
            return false;
    return !ia.getObj() && !ib.getObj();
}

RubiMatcher::RubiMatcher(LispEnvironment& env) :
    env_(env),
    Pattern_(env.HashTable().LookUp("Pattern")),
    Blank_(env.HashTable().LookUp("Blank")),
    Rational_(env.HashTable().LookUp("Rational")),
    Complex_(env.HashTable().LookUp("Complex")),
    Integer_(env.HashTable().LookUp("Integer")),
    Real_(env.HashTable().LookUp("Real")),
    String_(env.HashTable().LookUp("String")),
    Symbol_(env.HashTable().LookUp("Symbol"))
{
}

bool RubiMatcher::Match(const LispPtr& aPattern, const LispPtr& aExpression, Bindings& aOut)
{
    return Match(aPattern, aExpression, [&aOut](const Bindings& b) {
        aOut = b;
        return true;
    });
}

bool RubiMatcher::Match(const LispPtr& aPattern, const LispPtr& aExpression, const Continuation& aAccept)
{
    bindings_.clear();
    return match(aPattern, aExpression, [&] { return aAccept(bindings_); });
}

bool RubiMatcher::isNumberAtom(const LispPtr& e) const
{
    return !e->SubList() && e->Number(env_.Precision());
}

// Rational(p, q) and Complex(a, b) with numeric parts are atoms in Mathematica
bool RubiMatcher::isAtomicNumber(const LispPtr& e) const
{
    const LispString* h = headName(e);
    if (h != Rational_ && h != Complex_)
        return false;
    const Args as = arguments(e);
    if (as.size() != 2)
        return false;
    for (const LispPtr& a : as) {
        if (isNumberAtom(a)) {
            if (h == Rational_ && !a->Number(env_.Precision())->IsInt())
                return false;
            continue;
        }
        if (h == Rational_ || !isAtomicNumber(a) || headName(a) != Rational_)
            return false;
    }
    return true;
}

bool RubiMatcher::hasHead(const LispPtr& e, const LispPtr& h) const
{
    if (h->SubList()) {
        const LispPtr* sub = e->SubList();
        return sub && *sub && !isAtomicNumber(e) && RubiSame(*sub, h);
    }
    const LispString* name = h->String();
    if (!e->SubList()) {
        if (const BigNumber* n = e->Number(env_.Precision()))
            return name == (n->IsInt() ? Integer_ : Real_);
        const LispString* s = e->String();
        const bool isString = s && !s->empty() && (*s)[0] == '"';
        return name == (isString ? String_ : Symbol_);
    }
    return headName(e) == name;
}

const LispPtr* RubiMatcher::bound(const LispString* name) const
{
    for (const Binding& b : bindings_)
        if (b.name == name)
            return &b.value;
    return nullptr;
}

bool RubiMatcher::match(const LispPtr& p, const LispPtr& e, const Next& k)
{
    const LispString* h = headName(p);
    if (h == Pattern_) {
        const Args as = arguments(p);
        if (as.size() == 2 && !as[0]->SubList())
            return matchPattern(as[0]->String(), as[1], e, k);
    } else if (h == Blank_) {
        const Args as = arguments(p);
        if (as.empty())
            return k();
        if (as.size() == 1)
            return hasHead(e, as[0]) && k();
    }

    const LispPtr* sub = p->SubList();
    if (sub && *sub)
        return matchCall(p, e, k);
    return RubiSame(p, e) && k();
}

// x already bound: the same expression, and its pattern again; otherwise
// bind x once its pattern matches, and unbind it when the rest fails
bool RubiMatcher::matchPattern(const LispString* name, const LispPtr& p, const LispPtr& e, const Next& k)
{
    if (const LispPtr* v = bound(name)) {
        if (!RubiSame(*v, e))
            return false;
        return match(p, e, k);
    }
    return match(p, e, [&] {
        bindings_.push_back(Binding{name, e});
        if (k())
            return true;
        bindings_.pop_back();
        return false;
    });
}

bool RubiMatcher::matchCall(const LispPtr& p, const LispPtr& e, const Next& k)
{
    const LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return false;
    const Args ps = elements(p);
    const Args es = elements(e);
    if (ps.size() != es.size())
        return false;
    // a number only matches a call with its own head, Rational or Complex
    if (isAtomicNumber(e) && (ps[0]->SubList() || ps[0]->String() != es[0]->String()))
        return false;
    return matchSequence(ps, es, 0, k);
}

bool RubiMatcher::matchSequence(const Args& ps, const Args& es, std::size_t i, const Next& k)
{
    if (i == ps.size())
        return k();
    return match(ps[i], es[i], [&] { return matchSequence(ps, es, i + 1, k); });
}

// RubiMatch(pattern, expression): the bindings of the first match as a list
// of {name, value} pairs, or False
void LispRubiMatch(LispEnvironment& aEnvironment, int aStackTop)
{
    RubiMatcher matcher(aEnvironment);
    RubiMatcher::Bindings bindings;
    if (!matcher.Match(ARGUMENT(1), ARGUMENT(2), bindings)) {
        RESULT = aEnvironment.iFalse->Copy();
        return;
    }

    LispObject* list = aEnvironment.iList->Copy();
    LispPtr* tail = &list->Nixed();
    for (const RubiMatcher::Binding& b : bindings) {
        LispObject* pair = aEnvironment.iList->Copy();
        pair->Nixed() = LispAtom::New(aEnvironment, *b.name);
        pair->Nixed()->Nixed() = b.value->Copy();
        *tail = LispSubList::New(pair);
        tail = &(*tail)->Nixed();
    }
    RESULT = LispSubList::New(list);
}
