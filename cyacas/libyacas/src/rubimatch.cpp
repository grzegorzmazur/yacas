// Pattern matching for the Rubi engine; see yacas/rubimatch.h.

#include "yacas/rubimatch.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/numbers.h"
#include "yacas/standard.h"

#include <algorithm>
#include <numeric>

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

RubiMatcher::RubiMatcher(LispEnvironment& env, Test test, Check* check) :
    env_(env),
    test_(std::move(test)),
    check_(check),
    Pattern_(env.HashTable().LookUp("Pattern")),
    Plus_(env.HashTable().LookUp("Plus")),
    Times_(env.HashTable().LookUp("Times")),
    Blank_(env.HashTable().LookUp("Blank")),
    Optional_(env.HashTable().LookUp("Optional")),
    BlankSequence_(env.HashTable().LookUp("BlankSequence")),
    BlankNullSequence_(env.HashTable().LookUp("BlankNullSequence")),
    Sequence_(env.HashTable().LookUp("Sequence")),
    Power_(env.HashTable().LookUp("Power")),
    Condition_(env.HashTable().LookUp("Condition")),
    Rational_(env.HashTable().LookUp("Rational")),
    Complex_(env.HashTable().LookUp("Complex")),
    Integer_(env.HashTable().LookUp("Integer")),
    Real_(env.HashTable().LookUp("Real")),
    String_(env.HashTable().LookUp("String")),
    Symbol_(env.HashTable().LookUp("Symbol")),
    zero_(LispAtom::New(env, "0")),
    one_(LispAtom::New(env, "1"))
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
    } else if (h == BlankSequence_ || h == BlankNullSequence_) {
        // against Sequence(...) of the arguments it takes (see matchArguments)
        const Args as = arguments(p);
        if (as.size() > 1 || headName(e) != Sequence_)
            return false;
        if (as.size() == 1)
            for (const LispPtr& x : arguments(e))
                if (!hasHead(x, as[0]))
                    return false;
        return k();
    } else if (isOptional(p)) {
        return match(arguments(p)[0], e, k);
    } else if (h == Condition_) {
        const Args as = arguments(p);
        if (as.size() == 2)
            return test_ && match(as[0], e, [&] { return test_(as[1], bindings_) && k(); });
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
        const std::size_t mark = check_ ? check_->Mark() : 0;
        if ((!check_ || check_->Bound(bindings_)) && k())
            return true;
        if (check_)
            check_->Restore(mark);
        bindings_.pop_back();
        return false;
    });
}

bool RubiMatcher::matchCall(const LispPtr& p, const LispPtr& e, const Next& k)
{
    const LispString* h = headName(p);

    if (h == Plus_ || h == Times_) {
        const Args ps = arguments(p);
        if (headName(e) == h)
            return matchOrderless(h, ps, arguments(e), k);
        // with optional arguments, anything else is a sum or product of one
        if (std::any_of(ps.begin(), ps.end(), [this](const LispPtr& q) { return isOptional(q); }))
            return matchOrderless(h, ps, Args{e}, k);
        return false;
    }

    // x_^m_. : a power, or anything else as its base with m = 1
    if (h == Power_) {
        const Args ps = arguments(p);
        if (ps.size() == 2 && isOptional(ps[1])) {
            if (headName(e) == Power_ && matchArguments(p, e, k))
                return true;
            return match(ps[0], e, [&] { return matchDefault(ps[1], one_, k); });
        }
    }

    return matchArguments(p, e, k);
}

// a call against a call with as many arguments, head and arguments in order
bool RubiMatcher::matchArguments(const LispPtr& p, const LispPtr& e, const Next& k)
{
    const LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return false;
    const Args ps = elements(p);
    const Args es = elements(e);
    // a number only matches a call with its own head, Rational or Complex
    if (isAtomicNumber(e) && (ps[0]->SubList() || ps[0]->String() != es[0]->String()))
        return false;
    // a last argument x__ or x___ takes the arguments left, as Sequence(...)
    if (const std::size_t least = sequenceMinimum(ps.back()); least != std::size_t(-1)) {
        const std::size_t fixed = ps.size() - 1;
        if (es.size() < fixed + least)
            return false;
        const Args front(ps.begin(), ps.end() - 1);
        const Args first(es.begin(), es.begin() + static_cast<std::ptrdiff_t>(fixed));
        const Args rest(es.begin() + static_cast<std::ptrdiff_t>(fixed), es.end());
        const LispPtr seq = call(Sequence_, rest);
        return matchSequence(front, first, 0, [&] { return match(ps.back(), seq, k); });
    }
    if (ps.size() == es.size()) {
        // the arguments that match in one way only first (#572)
        Args qs{ps[0]}, fs{es[0]};
        for (int once = 1; once >= 0; --once)
            for (std::size_t i = 1; i < ps.size(); ++i)
                if (matchesOnce(ps[i]) == (once == 1)) {
                    qs.push_back(ps[i]);
                    fs.push_back(es[i]);
                }
        return matchSequence(qs, fs, 0, k);
    }
    // trailing optional arguments with defaults may be left out: f(x_, y_:0)
    if (ps.size() < es.size())
        return false;
    for (std::size_t i = es.size(); i < ps.size(); ++i)
        if (!isOptional(ps[i]) || arguments(ps[i]).size() != 2)
            return false;
    const Args present(ps.begin(), ps.begin() + static_cast<std::ptrdiff_t>(es.size()));
    std::function<bool(std::size_t)> defaults = [&](std::size_t i) -> bool {
        if (i == ps.size())
            return k();
        return matchDefault(ps[i], ps[i], [&] { return defaults(i + 1); });
    };
    return matchSequence(present, es, 0, [&] { return defaults(es.size()); });
}

// whether p matches an argument in one way at most: an atom, x_, x_h, or
// x_. (present)
bool RubiMatcher::matchesOnce(const LispPtr& p) const
{
    if (!p->SubList())
        return true;
    LispPtr q = p;
    if (isOptional(q))
        q = arguments(q)[0];
    if (headName(q) != Pattern_ || arguments(q).size() != 2)
        return false;
    const LispPtr b = arguments(q)[1];
    return headName(b) == Blank_ && arguments(b).size() <= 1;
}

bool RubiMatcher::matchSequence(const Args& ps, const Args& es, std::size_t i, const Next& k)
{
    if (i == ps.size())
        return k();
    return match(ps[i], es[i], [&] { return matchSequence(ps, es, i + 1, k); });
}

// ---------------------------------------------------------------- orderless

bool RubiMatcher::isOptional(const LispPtr& p) const
{
    if (headName(p) != Optional_)
        return false;
    const std::size_t n = arguments(p).size();
    return n == 1 || n == 2;
}

// 1 for x__ (BlankSequence), 0 for x___ (BlankNullSequence), named or
// not; -1 for any other pattern
std::size_t RubiMatcher::sequenceMinimum(const LispPtr& p) const
{
    LispPtr q = p;
    if (headName(q) == Pattern_ && arguments(q).size() == 2)
        q = arguments(q)[1];
    const LispString* h = headName(q);
    if (h == BlankSequence_)
        return 1;
    if (h == BlankNullSequence_)
        return 0;
    return std::size_t(-1);
}

// Optional(q) or Optional(q, d) left out: q matches its default, d or the
// default of the context
bool RubiMatcher::matchDefault(const LispPtr& p, const LispPtr& d, const Next& k)
{
    const Args as = arguments(p);
    return match(as[0], as.size() == 2 ? as[1] : d, k);
}

// the pattern arguments from i on that cannot be left out
std::size_t RubiMatcher::required(const Args& ps, std::size_t i) const
{
    return static_cast<std::size_t>(
        std::count_if(ps.begin() + static_cast<std::ptrdiff_t>(i), ps.end(),
                      [this](const LispPtr& p) { return !isOptional(p); }));
}

// whether a call pattern can match something with another head: a sum,
// product or power pattern with optional arguments
bool RubiMatcher::mayMatchOtherHeads(const LispPtr& p) const
{
    const LispString* h = headName(p);
    const Args as = arguments(p);
    if (h == Plus_ || h == Times_)
        return std::any_of(as.begin(), as.end(), [this](const LispPtr& q) { return isOptional(q); });
    return h == Power_ && as.size() == 2 && isOptional(as[1]);
}

// false when p can't match e by the heads of the calls in p (outside
// patterns, blanks and optional arguments): a quick test, true when unsure
bool RubiMatcher::mayMatch(const LispPtr& p, const LispPtr& e) const
{
    const LispString* g = headName(p);
    if (!g || g == Pattern_ || g == Blank_ || g == Optional_ || g == Condition_ || mayMatchOtherHeads(p))
        return true;
    if (headName(e) != g)
        return false;
    // a power's base and exponent; the arguments of other calls of as many
    // arguments, but sums and products, whose arguments are shared out
    if (g == Plus_ || g == Times_)
        return true;
    const Args qs = arguments(p);
    const Args fs = arguments(e);
    if (qs.size() != fs.size())
        return true;
    for (std::size_t i = 0; i < qs.size(); ++i)
        if (!mayMatch(qs[i], fs[i]))
            return false;
    return true;
}

// whether p can match a call of h with several arguments: Blank() or
// Blank(h), named, optional or with a condition or not
bool RubiMatcher::canTakeSeveral(const LispString* h, const LispPtr& p) const
{
    LispPtr q = p;
    for (;;) {
        if (isOptional(q) || (headName(q) == Condition_ && arguments(q).size() == 2)) {
            q = arguments(q)[0];
            continue;
        }
        if (headName(q) != Pattern_)
            break;
        const Args as = arguments(q);
        if (as.size() != 2)
            break;
        q = as[1];
    }
    if (headName(q) != Blank_)
        return false;
    const Args bs = arguments(q);
    return bs.empty() || (bs.size() == 1 && !bs[0]->SubList() && bs[0]->String() == h);
}

// whether p, not a blank, can match a call of h as a whole: a call of h, or
// a power of one with an optional exponent. The last pattern argument takes
// the arguments left as h(...) then, as Mathematica's Flat matching does:
// e_.*(f_.*(a_.+b_.*x_)^p_.*(c_.+d_.*x_)^q_.)^r_. matches c*x/(a+b*x)
// with r = 1 (#656)
bool RubiMatcher::matchesCallOf(const LispString* h, const LispPtr& p) const
{
    LispPtr q = p;
    while (isOptional(q) || (headName(q) == Condition_ && arguments(q).size() == 2) ||
           (headName(q) == Pattern_ && arguments(q).size() == 2))
        q = arguments(q)[headName(q) == Pattern_ ? 1 : 0];
    if (headName(q) == h)
        return true;
    const Args as = arguments(q);
    return headName(q) == Power_ && as.size() == 2 && isOptional(as[1]) && matchesCallOf(h, as[0]);
}

// The arguments es of a Plus or Times (head h) are shared out among the
// pattern arguments ps, every one of them used once. Pattern arguments take
// their share from left to right; a pattern argument that can match a call
// of h (see canTakeSeveral) can take several arguments, as h(...) of them.
// Shares are tried from the smallest, and among those of a size in the
// order of the arguments; the last pattern argument takes what is left. For
// x_ + y_ against a + b + c this gives Mathematica's order (see the
// ReplaceList documentation): {a, b+c}, {b, a+c}, {c, a+b}, {a+b, c},
// {a+c, b}, {b+c, a}. An optional pattern argument takes no share, and its
// default (0 in Plus, 1 in Times), after every share it could take. Shares
// too small for the pattern arguments after them to take the rest are not
// tried.
bool RubiMatcher::matchOrderless(const LispString* h, const Args& ps, const Args& es, const Next& k)
{
    if (required(ps, 0) > es.size())
        return false;
    // a pattern variable bound already (x_ in x_*a_. + x_*b_.) takes its
    // value's arguments, or the value: found directly, rather than among
    // all the shares, exponentially many
    {
        Args qs;
        Args rest = es;
        bool any = false;
        for (const LispPtr& p : ps) {
            const LispPtr* v = nullptr;
            if (headName(p) == Pattern_) {
                const Args as = arguments(p);
                if (as.size() == 2 && !as[0]->SubList() && headName(as[1]) == Blank_)
                    v = bound(as[0]->String());
            }
            if (!v) {
                qs.push_back(p);
                continue;
            }
            any = true;
            for (const LispPtr& x : headName(*v) == h ? arguments(*v) : Args{*v}) {
                const auto it = std::find_if(rest.begin(), rest.end(), [&](const LispPtr& y) { return RubiSame(x, y); });
                if (it == rest.end())
                    return false;
                rest.erase(it);
            }
        }
        if (any)
            return matchOrderless(h, qs, rest, k);
    }
    // fail fast: a pattern argument that is a call of g (not a pattern) only
    // matches an argument that is a call of g, and so on inside (see
    // mayMatch); otherwise the shares of the pattern arguments before it
    // would all be tried, exponentially many
    for (const LispPtr& p : ps) {
        const LispString* g = headName(p);
        if (!g || g == Pattern_ || g == Blank_ || g == Optional_ || g == Condition_ || mayMatchOtherHeads(p))
            continue;
        if (std::none_of(es.begin(), es.end(), [&](const LispPtr& e) { return mayMatch(p, e); }))
            return false;
    }
    std::vector<bool> used(es.size(), false);
    return share(h, ps, 0, es, used, k);
}

// the sizes of the shares the pattern argument ps[i] may take of the n
// arguments left, needed of them going to the pattern arguments after it:
// {smallest, largest}, none when largest < smallest
std::pair<std::size_t, std::size_t> RubiMatcher::shareSizes(const LispString* h, const Args& ps, std::size_t i,
                                                            std::size_t n, std::size_t needed) const
{
    const bool several = canTakeSeveral(h, ps[i]);
    if (i + 1 == ps.size())
        return {n, n == 1 || several || matchesCallOf(h, ps[i]) ? n : 0};
    if (!several)
        return {1, std::min<std::size_t>(1, n - needed)};
    // when the pattern arguments after this one take one argument each at
    // most, this one must leave no more than there are of them: the other
    // shares can't match, and there are exponentially many
    std::size_t smallest = 1;
    const std::size_t after = ps.size() - i - 1;
    if (!matchesCallOf(h, ps.back()) && n > after &&
        std::none_of(ps.begin() + static_cast<std::ptrdiff_t>(i + 1), ps.end(),
                     [&](const LispPtr& q) { return canTakeSeveral(h, q); }))
        smallest = n - after;
    return {smallest, n - needed};
}

namespace {

// the next combination of pick.size() indices below n in lexicographic
// order; false after the last
bool nextCombination(std::vector<std::size_t>& pick, std::size_t n)
{
    const std::size_t size = pick.size();
    std::size_t j = size;
    while (j > 0 && pick[j - 1] == n - size + j - 1)
        --j;
    if (j == 0)
        return false;
    ++pick[j - 1];
    for (std::size_t m = j; m < size; ++m)
        pick[m] = pick[m - 1] + 1;
    return true;
}

} // namespace

// ps[i] against the arguments es[left[j]], j in pick, as one argument or
// a call of h, those marked used meanwhile
bool RubiMatcher::matchShare(const LispString* h, const LispPtr& p, const Args& es,
                             const std::vector<std::size_t>& left, const std::vector<std::size_t>& pick,
                             std::vector<bool>& used, const Next& k)
{
    Args part;
    for (std::size_t j : pick)
        part.push_back(es[left[j]]);
    const LispPtr e = part.size() == 1 ? part[0] : call(h, part);
    for (std::size_t j : pick)
        used[left[j]] = true;
    const bool found = match(p, e, k);
    for (std::size_t j : pick)
        used[left[j]] = false;
    return found;
}

bool RubiMatcher::share(const LispString* h, const Args& ps, std::size_t i, const Args& es,
                        std::vector<bool>& used, const Next& k)
{
    std::vector<std::size_t> left;
    for (std::size_t j = 0; j < es.size(); ++j)
        if (!used[j])
            left.push_back(j);

    if (i == ps.size())
        return left.empty() && k();

    const std::size_t needed = required(ps, i + 1);
    const bool optional = isOptional(ps[i]);
    if (left.size() < needed + (optional ? 0 : 1))
        return false;

    const auto next = [&] { return share(h, ps, i + 1, es, used, k); };
    const auto [smallest, largest] = shareSizes(h, ps, i, left.size(), needed);
    for (std::size_t size = smallest; size >= 1 && size <= largest; ++size) {
        // combinations of size indices into left, in lexicographic order
        std::vector<std::size_t> pick(size);
        std::iota(pick.begin(), pick.end(), std::size_t(0));
        do {
            if (matchShare(h, ps[i], es, left, pick, used, next))
                return true;
        } while (nextCombination(pick, left.size()));
    }

    return optional && matchDefault(ps[i], h == Plus_ ? zero_ : one_, next);
}

LispPtr RubiMatcher::call(const LispString* h, const Args& as)
{
    LispObject* first = LispAtom::New(env_, *h);
    LispPtr* tail = &first->Nixed();
    for (const LispPtr& a : as) {
        *tail = a->Copy();
        tail = &(*tail)->Nixed();
    }
    return LispPtr(LispSubList::New(first));
}
