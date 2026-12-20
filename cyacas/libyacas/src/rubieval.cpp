// Evaluation and rule application for the Rubi engine; see yacas/rubieval.h.

#include "yacas/rubieval.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/lispeval.h"
#include "yacas/lispuserfunc.h"
#include "yacas/rubibuiltins.h"
#include "yacas/rubicanonical.h"
#include "yacas/rubirules.h"
#include "yacas/standard.h"

#include <string>

#define RESULT aEnvironment.iStack[aStackTop]
#define ARGUMENT(i) aEnvironment.iStack[aStackTop + i]

namespace {

using Args = std::vector<LispPtr>;
using Bindings = RubiMatcher::Bindings;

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

const LispString* headName(const LispPtr& e)
{
    const LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return nullptr;
    return (*sub)->String();
}

LispPtr list(const Args& xs)
{
    LispObject* first = xs.empty() ? nullptr : xs[0]->Copy();
    LispPtr* tail = first ? &first->Nixed() : nullptr;
    for (std::size_t i = 1; i < xs.size(); ++i) {
        *tail = xs[i]->Copy();
        tail = &(*tail)->Nixed();
    }
    return LispPtr(LispSubList::New(first));
}

} // namespace

RubiEvaluator::RubiEvaluator(LispEnvironment& env) : env_(env)
{
    auto name = [&env](const char* s) { return env.HashTable().LookUp(s); };
    Plus_ = name("Plus");
    Times_ = name("Times");
    Power_ = name("Power");
    Rational_ = name("Rational");
    Complex_ = name("Complex");
    And_ = name("And");
    Or_ = name("Or");
    Not_ = name("Not");
    If_ = name("If");
    TrueQ_ = name("TrueQ");
    SameQ_ = name("SameQ");
    UnsameQ_ = name("UnsameQ");
    MatchQ_ = name("MatchQ");
    List_ = name("List");
    CompoundExpression_ = name("CompoundExpression");
    Set_ = name("Set");
    With_ = name("With");
    Module_ = name("Module");
    Block_ = name("Block");
    Condition_ = name("Condition");
    Pattern_ = name("Pattern");
    Hold_ = name("Hold");
    True_ = name("True");
    False_ = name("False");
    Null_ = name("Null");
}

LispPtr RubiEvaluator::call(const LispPtr& h, const Args& as) const
{
    Args xs{h};
    xs.insert(xs.end(), as.begin(), as.end());
    return list(xs);
}

LispPtr RubiEvaluator::call(const LispString* h, const Args& as) const
{
    return call(LispPtr(LispAtom::New(env_, *h)), as);
}

LispPtr RubiEvaluator::boolean(bool b) const
{
    return LispPtr(LispAtom::New(env_, b ? *True_ : *False_));
}

bool RubiEvaluator::isTrue(const LispPtr& e) const
{
    return !e->SubList() && e->String() == True_;
}

bool RubiEvaluator::isFalse(const LispPtr& e) const
{
    return !e->SubList() && e->String() == False_;
}

LispPtr RubiEvaluator::Substitute(const LispPtr& e, const Bindings& b) const
{
    if (b.empty())
        return e;
    LispPtr* sub = e->SubList();
    if (!sub) {
        const LispString* s = e->String();
        for (auto it = b.rbegin(); it != b.rend(); ++it)
            if (it->name == s)
                return it->value;
        return e;
    }
    if (!*sub)
        return e;
    const Args xs = elements(e);
    Args ys;
    bool changed = false;
    for (const LispPtr& x : xs) {
        ys.push_back(Substitute(x, b));
        changed = changed || ys.back().ptr() != x.ptr();
    }
    return changed ? list(ys) : e;
}

bool RubiEvaluator::Match(const LispPtr& aPattern, const LispPtr& aExpression,
                          const RubiMatcher::Continuation& aAccept)
{
    RubiMatcher matcher(env_, [this](const LispPtr& test, const Bindings& b) {
        return isTrue(Evaluate(Substitute(test, b)));
    });
    return matcher.Match(aPattern, aExpression, aAccept);
}

std::optional<LispPtr> RubiEvaluator::Apply(const LispPtr& aLhs, const LispPtr& aRhs, const LispPtr& aExpression,
                                            const std::function<void()>& aCommit)
{
    // the result is evaluated once the matcher is done: evaluating it inside
    // the matcher's continuation would keep the matcher's frames on the
    // stack for every rule applied within
    std::optional<LispPtr> body;
    Match(aLhs, aExpression, [&](const Bindings& b) {
        body = rightHandSide(Substitute(aRhs, b));
        return body.has_value();
    });
    if (!body)
        return std::nullopt;
    if (aCommit)
        aCommit();
    return Evaluate(*body);
}

// what the right-hand side of a rule evaluates, with its conditions checked
// and its locals put in; nothing when one of the conditions fails
std::optional<LispPtr> RubiEvaluator::rightHandSide(const LispPtr& r)
{
    const LispString* h = headName(r);
    const Args as = arguments(r);
    if (h == Condition_ && as.size() == 2) {
        if (!isTrue(Evaluate(as[1])))
            return std::nullopt;
        return rightHandSide(as[0]);
    }
    if ((h == With_ || h == Module_ || h == Block_) && as.size() == 2 && headName(as[0]) == List_)
        return rightHandSide(scope(h, as[0], as[1]));
    return r;
}

// the body of With, Module or Block with its locals put in
LispPtr RubiEvaluator::scope(const LispString* h, const LispPtr& locals, const LispPtr& body)
{
    Bindings b;
    for (const LispPtr& v : arguments(locals)) {
        const Args sv = arguments(v);
        const bool set = headName(v) == Set_ && sv.size() == 2 && !sv[0]->SubList();
        if (!set && (v->SubList() || h == With_))
            continue;
        const LispString* name = set ? sv[0]->String() : v->String();
        if (h == With_) {
            b.push_back(RubiMatcher::Binding{name, Evaluate(sv[1])});
            continue;
        }
        LispPtr local(LispAtom::New(env_, *name + "$" + std::to_string(++fresh_)));
        if (set)
            values_[local->String()] = Evaluate(sv[1]);
        b.push_back(RubiMatcher::Binding{name, local});
    }
    return Substitute(body, b);
}

// And and Or, from the left, stopping at the first False (And) or True (Or)
LispPtr RubiEvaluator::logical(const LispString* h, const Args& as)
{
    const bool isAnd = h == And_;
    Args kept;
    for (const LispPtr& a : as) {
        const LispPtr v = Evaluate(a);
        if (isAnd ? isFalse(v) : isTrue(v))
            return v;
        if (!(isAnd ? isTrue(v) : isFalse(v)))
            kept.push_back(v);
    }
    if (kept.empty())
        return boolean(isAnd);
    if (kept.size() == 1)
        return kept[0];
    return call(h, kept);
}

// f(...) by the yacas function Rubi'f, if there is one
LispPtr RubiEvaluator::delegate(const LispString* h, const Args& as)
{
    const LispString* f = env_.HashTable().LookUp("Rubi'" + *h);
    if (env_.UserFunctions().find(f) == env_.UserFunctions().end())
        return call(h, as);

    Args held;
    for (const LispPtr& a : as)
        held.push_back(call(Hold_, {a}));
    LispPtr r;
    LispPtr c = call(f, held);
    env_.iEvaluator->Eval(env_, r, c);
    if (headName(r) == f)
        return call(h, as);
    return Evaluate(r);
}

LispPtr RubiEvaluator::Evaluate(const LispPtr& e)
{
    // nesting counts together with yacas's own (the engine calls yacas
    // functions, which may call the engine)
    struct Depth {
        LispEnvironment& env;
        explicit Depth(LispEnvironment& e) : env(e)
        {
            if (++env.iEvalDepth >= env.iMaxEvalDepth) {
                --env.iEvalDepth;
                throw LispErrMaxRecurseDepthReached();
            }
        }
        ~Depth() { --env.iEvalDepth; }
        Depth(const Depth&) = delete;
        Depth& operator=(const Depth&) = delete;
    } depth(env_);

    LispPtr* sub = e->SubList();
    if (!sub) {
        const auto it = values_.find(e->String());
        if (it != values_.end())
            return it->second;
        const LispPtr* v = RubiValueOf(env_, e->String());
        return v ? *v : e;
    }
    if (!*sub)
        return e;

    const Args as = arguments(e);
    const LispString* h = (*sub)->String();
    if (!h) {
        Args xs;
        for (const LispPtr& a : as)
            xs.push_back(Evaluate(a));
        return call(Evaluate(*sub), xs);
    }

    // held arguments
    if (h == Condition_ || h == Hold_)
        return e;
    if (h == Pattern_ && as.size() == 2)
        return call(h, {as[0], Evaluate(as[1])});
    if (h == And_ || h == Or_)
        return logical(h, as);
    if (h == If_ && as.size() >= 2 && as.size() <= 4) {
        const LispPtr c = Evaluate(as[0]);
        if (isTrue(c))
            return Evaluate(as[1]);
        if (isFalse(c))
            return as.size() >= 3 ? Evaluate(as[2]) : LispPtr(LispAtom::New(env_, *Null_));
        if (as.size() == 4)
            return Evaluate(as[3]);
        Args xs{c};
        xs.insert(xs.end(), as.begin() + 1, as.end());
        return call(h, xs);
    }
    if ((h == With_ || h == Module_ || h == Block_) && as.size() == 2 && headName(as[0]) == List_)
        return Evaluate(scope(h, as[0], as[1]));
    if (h == CompoundExpression_) {
        LispPtr r(LispAtom::New(env_, *Null_));
        for (const LispPtr& a : as)
            r = Evaluate(a);
        return r;
    }
    if (h == Set_ && as.size() == 2 && !as[0]->SubList()) {
        LispPtr v = Evaluate(as[1]);
        values_[as[0]->String()] = v;
        return v;
    }

    Args xs;
    for (const LispPtr& a : as)
        xs.push_back(Evaluate(a));

    if (h == Not_ && xs.size() == 1) {
        if (isTrue(xs[0]) || isFalse(xs[0]))
            return boolean(isFalse(xs[0]));
        return call(h, xs);
    }
    if (h == TrueQ_ && xs.size() == 1)
        return boolean(isTrue(xs[0]));
    if ((h == SameQ_ || h == UnsameQ_) && xs.size() == 2)
        return boolean(RubiSame(xs[0], xs[1]) == (h == SameQ_));
    if (h == MatchQ_ && xs.size() == 2)
        return boolean(Match(xs[1], xs[0], [](const Bindings&) { return true; }));
    if (h == Plus_ || h == Times_ || h == Power_ || h == Rational_ || h == Complex_) {
        LispPtr r;
        RubiCanonical(env_, r, call(h, xs));
        return r;
    }
    if (h == List_)
        return call(h, xs);
    if (auto r = RubiBuiltin(env_, *this, h, xs))
        return *r;
    if (RubiHasRules(env_, h))
        if (auto r = RubiDispatch(env_, *this, call(h, xs)))
            return *r;
    return delegate(h, xs);
}

// ================================================================= builtins

namespace {

// {{name, value}, ...}
LispPtr bindingList(LispEnvironment& env, const Bindings& bindings)
{
    Args pairs{LispPtr(env.iList->Copy())};
    for (const RubiMatcher::Binding& b : bindings)
        pairs.push_back(list({LispPtr(env.iList->Copy()), LispPtr(LispAtom::New(env, *b.name)), b.value}));
    return list(pairs);
}

} // namespace

// RubiMatch(pattern, expression): the bindings of the first match as a list
// of {name, value} pairs, or False
void LispRubiMatch(LispEnvironment& aEnvironment, int aStackTop)
{
    RubiEvaluator evaluator(aEnvironment);
    Bindings bindings;
    const bool found = evaluator.Match(ARGUMENT(1), ARGUMENT(2), [&](const Bindings& b) {
        bindings = b;
        return true;
    });
    RESULT = found ? bindingList(aEnvironment, bindings) : LispPtr(aEnvironment.iFalse->Copy());
}

// RubiMatchList(pattern, expression): the bindings of every match, in the
// order the matcher tries them
void LispRubiMatchList(LispEnvironment& aEnvironment, int aStackTop)
{
    RubiEvaluator evaluator(aEnvironment);
    Args all{LispPtr(aEnvironment.iList->Copy())};
    evaluator.Match(ARGUMENT(1), ARGUMENT(2), [&](const Bindings& b) {
        all.push_back(bindingList(aEnvironment, b));
        return false;
    });
    RESULT = list(all);
}

// RubiEvaluate(expression)
void LispRubiEvaluate(LispEnvironment& aEnvironment, int aStackTop)
{
    RubiEvaluator evaluator(aEnvironment);
    RESULT = evaluator.Evaluate(ARGUMENT(1))->Copy();
}

// RubiApply(lhs, rhs, expression): {result} when the rule lhs :> rhs
// applies to expression, {} when it does not
void LispRubiApply(LispEnvironment& aEnvironment, int aStackTop)
{
    RubiEvaluator evaluator(aEnvironment);
    const std::optional<LispPtr> r = evaluator.Apply(ARGUMENT(1), ARGUMENT(2), ARGUMENT(3));
    Args xs{LispPtr(aEnvironment.iList->Copy())};
    if (r)
        xs.push_back(*r);
    RESULT = list(xs);
}
