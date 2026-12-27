// Evaluation and rule application for the Rubi engine; see yacas/rubieval.h.

#include "yacas/rubieval.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/lispeval.h"
#include "yacas/lispuserfunc.h"
#include "yacas/numbers.h"
#include "yacas/rubibuiltins.h"
#include "yacas/rubicanonical.h"
#include "yacas/rubirules.h"
#include "yacas/stackguard.h"
#include "yacas/standard.h"

#include <algorithm>
#include <cctype>
#include <cstdint>
#include <limits>
#include <map>
#include <string>
#include <vector>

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

// The work counted is the number of calls evaluated. TimeConstrained turns
// its seconds into a number of them, at a rate of this machine's order, so
// that what passes the limit is the same everywhere (#689)
struct RubiWork {
    static constexpr std::uint64_t Never = std::numeric_limits<std::uint64_t>::max();
    std::uint64_t count = 0;
    // the counts at which the TimeConstrained under way give up, outermost
    // first, and the least of them
    std::vector<std::uint64_t> limits;
    std::uint64_t nearest = Never;

    void push(std::uint64_t limit)
    {
        limits.push_back(limit);
        nearest = std::min(nearest, limit);
    }
    void pop()
    {
        limits.pop_back();
        nearest = limits.empty() ? Never : *std::min_element(limits.begin(), limits.end());
    }
    void step()
    {
        if (++count > nearest)
            expire();
    }
    // the outermost limit passed gives up
    [[noreturn]] void expire() const
    {
        std::size_t level = 0;
        while (count <= limits[level])
            ++level;
        throw RubiTimeout{level};
    }
};

namespace {

RubiWork& workOf(LispEnvironment& env)
{
    return env.State<RubiWork>();
}

// no limit while yacas evaluates: the engine's calls into yacas functions
// would otherwise be left in the middle
class Unlimited {
public:
    explicit Unlimited(RubiWork& w) : w_(w), limits_(std::move(w.limits)), nearest_(w.nearest)
    {
        w_.limits.clear();
        w_.nearest = RubiWork::Never;
    }
    ~Unlimited()
    {
        w_.limits = std::move(limits_);
        w_.nearest = nearest_;
    }
    Unlimited(const Unlimited&) = delete;
    Unlimited& operator=(const Unlimited&) = delete;

private:
    RubiWork& w_;
    std::vector<std::uint64_t> limits_;
    std::uint64_t nearest_;
};

} // namespace

RubiEvaluator::RubiEvaluator(LispEnvironment& env) : env_(env), work_(workOf(env))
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
    Function_ = name("Function");
    Slot_ = name("Slot");
    Catch_ = name("Catch");
    Throw_ = name("Throw");
    Return_ = name("Return");
    Do_ = name("Do");
    While_ = name("While");
    Switch_ = name("Switch");
    Sum_ = name("Sum");
    Product_ = name("Product");
    Reap_ = name("Reap");
    Sow_ = name("Sow");
    AppendTo_ = name("AppendTo");
    HoldForm_ = name("HoldForm");
    Defer_ = name("Defer");
    Unevaluated_ = name("Unevaluated");
    RuleDelayed_ = name("RuleDelayed");
    TimeConstrained_ = name("TimeConstrained");
    Print_ = name("Print");
    Evaluated_ = name("RubiEvaluated");
    Sequence_ = name("Sequence");
    ReapList_ = name("ReapList");
}

LispPtr RubiEvaluator::Fresh(const std::string& name)
{
    return LispPtr(LispAtom::New(env_, name + "$" + std::to_string(++fresh_)));
}

const LispPtr* RubiEvaluator::Value(const LispString* aSymbol) const
{
    const auto it = values_.find(aSymbol);
    return it == values_.end() ? nullptr : &it->second;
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
    return substitute(e, b, markValues_);
}

LispPtr RubiEvaluator::substitute(const LispPtr& e, const Bindings& b, bool mark) const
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
    // what these hold isn't evaluated, or not right away: no marks in it
    if (const LispString* h = xs[0]->SubList() ? nullptr : xs[0]->String())
        if (h == Condition_ || h == Hold_ || h == Function_ || h == HoldForm_ || h == Defer_ || h == Unevaluated_ ||
            h == RuleDelayed_)
            mark = false;
    Args ys;
    bool changed = false;
    for (std::size_t i = 0; i < xs.size(); ++i) {
        const LispPtr& x = xs[i];
        LispPtr y = substitute(x, b, mark);
        // a value in an argument is evaluated already: marked, so that
        // evaluation doesn't go through it again (as Mathematica keeps
        // evaluated expressions from being evaluated again)
        if (mark && i > 0 && !x->SubList() && y.ptr() != x.ptr() && y->SubList())
            y = list({LispPtr(LispAtom::New(env_, *Evaluated_)), y});
        ys.push_back(y);
        changed = changed || ys.back().ptr() != x.ptr();
    }
    return changed ? list(ys) : e;
}

bool RubiEvaluator::Match(const LispPtr& aPattern, const LispPtr& aExpression,
                          const RubiMatcher::Continuation& aAccept, RubiMatcher::Check* aCheck)
{
    RubiMatcher matcher(
        env_, [this](const LispPtr& test, const Bindings& b) { return isTrue(Evaluate(Substitute(test, b))); },
        aCheck);
    return matcher.Match(aPattern, aExpression, aAccept);
}

namespace {

// the conjuncts of a rule's top-level condition and the pattern variables
// each one uses; how many can be tested while matching (#572)
struct Conjuncts {
    bool conditional = false;
    Args tests;
    std::vector<std::vector<const LispString*>> variables;
    std::size_t early = 0;
};

// the conjuncts of the condition at the top of the right-hand side, by
// rule (the cache keeps the rules it knows alive)
struct ConditionCache {
    std::map<const LispObject*, std::pair<LispPtr, Conjuncts>> rules;
};

void patternNames(const LispPtr& p, const LispString* pattern, std::vector<const LispString*>& out)
{
    const Args es = elements(p);
    if (es.empty())
        return;
    if (headName(p) == pattern && es.size() == 3 && !es[1]->SubList() && es[1]->String())
        out.push_back(es[1]->String());
    for (const LispPtr& e : es)
        patternNames(e, pattern, out);
}

// the atoms of e among names; whether e names one of avoid
bool uses(const LispPtr& e, const std::vector<const LispString*>& names, const std::vector<const LispString*>& avoid,
          std::vector<const LispString*>& out)
{
    if (!e->SubList()) {
        const LispString* s = e->String();
        if (!s)
            return false;
        if (std::find(avoid.begin(), avoid.end(), s) != avoid.end())
            return true;
        if (std::find(names.begin(), names.end(), s) != names.end() && std::find(out.begin(), out.end(), s) == out.end())
            out.push_back(s);
        return false;
    }
    bool any = false;
    for (const LispPtr& x : elements(e))
        any = uses(x, names, avoid, out) || any;
    return any;
}

// tests the conjuncts in order as the matcher binds the variables they use
class EarlyTests : public RubiMatcher::Check {
public:
    EarlyTests(const Conjuncts& c, std::function<bool(const LispPtr&, const Bindings&)> test) :
        c_(c), test_(std::move(test))
    {
    }

    bool Bound(const Bindings& b) override
    {
        while (done_ < c_.early) {
            for (const LispString* v : c_.variables[done_])
                if (std::none_of(b.begin(), b.end(), [v](const RubiMatcher::Binding& x) { return x.name == v; }))
                    return true;
            if (!test_(c_.tests[done_], b))
                return false;
            ++done_;
        }
        return true;
    }
    std::size_t Mark() const override { return done_; }
    void Restore(std::size_t mark) override { done_ = mark; }

private:
    const Conjuncts& c_;
    std::function<bool(const LispPtr&, const Bindings&)> test_;
    std::size_t done_ = 0;
};

} // namespace

std::optional<LispPtr> RubiEvaluator::Apply(const LispPtr& aLhs, const LispPtr& aRhs, const LispPtr& aExpression,
                                            const std::function<void()>& aCommit)
{
    auto& known = env_.State<ConditionCache>().rules;
    auto it = known.find(aRhs.ptr());
    if (it == known.end()) {
        if (known.size() > 100000)
            known.clear();
        Conjuncts c;
        const Args as = arguments(aRhs);
        if (headName(aRhs) == Condition_ && as.size() == 2) {
            c.conditional = true;
            c.tests = headName(as[1]) == And_ ? arguments(as[1]) : Args{as[1]};
            std::vector<const LispString*> names;
            patternNames(aLhs, Pattern_, names);
            const std::vector<const LispString*> avoid{env_.HashTable().LookUp("Int"),
                                                       env_.HashTable().LookUp("Subst"),
                                                       env_.HashTable().LookUp("Unintegrable")};
            // only cheap tests without side effects, so that what is
            // evaluated stays what Mathematica evaluates: structural and
            // number tests
            static const char* const cheap[] = {"FreeQ",   "IntegerQ", "IntegersQ", "RationalQ", "FractionQ",
                                                "HalfIntegerQ", "NumberQ", "NumericQ", "AtomQ", "EvenQ",
                                                "OddQ",    "IGtQ",     "ILtQ",      "IGeQ",      "ILeQ",
                                                "SameQ",   "UnsameQ",  "Not"};
            std::vector<const LispString*> allowed;
            for (const char* s : cheap)
                allowed.push_back(env_.HashTable().LookUp(s));
            std::function<bool(const LispPtr&)> isCheap = [&](const LispPtr& e) {
                const LispString* h = headName(e);
                if (!h || std::find(allowed.begin(), allowed.end(), h) == allowed.end())
                    return false;
                if (h == Not_)
                    return arguments(e).size() == 1 && isCheap(arguments(e)[0]);
                return true;
            };
            bool stop = false;
            for (const LispPtr& test : c.tests) {
                std::vector<const LispString*> vs;
                stop = uses(test, names, avoid, vs) || !isCheap(test) || stop;
                c.variables.push_back(vs);
                if (!stop)
                    ++c.early;
            }
        }
        it = known.emplace(aRhs.ptr(), std::make_pair(aRhs, std::move(c))).first;
    }
    const Conjuncts& c = it->second.second;
    auto test = [this](const LispPtr& t, const Bindings& b) { return isTrue(Evaluate(Substitute(t, b))); };

    // the result is evaluated once the matcher is done: evaluating it inside
    // the matcher's continuation would keep the matcher's frames on the
    // stack for every rule applied within
    std::optional<LispPtr> body;
    if (c.conditional && c.early > 0) {
        // the whole right-hand side as before once the match is complete:
        // the conjuncts tested early are cheap, and the values go into the
        // body as they did without the early tests
        EarlyTests early(c, test);
        Match(
            aLhs, aExpression,
            [&](const Bindings& b) {
                body = rightHandSide(Substitute(aRhs, b));
                return body.has_value();
            },
            &early);
    } else {
        Match(aLhs, aExpression, [&](const Bindings& b) {
            body = rightHandSide(Substitute(aRhs, b));
            return body.has_value();
        });
    }
    if (!body)
        return std::nullopt;
    if (aCommit)
        aCommit();
    try {
        return Evaluate(*body);
    } catch (const RubiReturn& r) {
        return r.value;
    }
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
    if ((h == With_ || h == Module_) && as.size() == 2 && headName(as[0]) == List_)
        return rightHandSide(scope(h, as[0], as[1]));
    if (h == Block_ && as.size() == 2 && headName(as[0]) == List_) {
        // the conditions in the body checked with the locals' values; the
        // body evaluated later, in a Block with the same values
        const Values vs = blockValues(as[0]);
        std::optional<LispPtr> body;
        {
            const Dynamic d(values_, vs);
            body = rightHandSide(as[1]);
        }
        if (!body)
            return std::nullopt;
        Args locals;
        for (const auto& [name, value] : vs)
            locals.push_back(call(Set_, {LispPtr(LispAtom::New(env_, *name)),
                                         list({LispPtr(LispAtom::New(env_, *Evaluated_)), value})}));
        return call(h, {call(List_, locals), *body});
    }
    return r;
}

// the values Block's locals take, evaluated outside the Block: a local
// without one has none (evaluates to itself)
RubiEvaluator::Values RubiEvaluator::blockValues(const LispPtr& locals)
{
    Values vs;
    for (const LispPtr& v : arguments(locals)) {
        const Args sv = arguments(v);
        if (headName(v) == Set_ && sv.size() == 2 && !sv[0]->SubList())
            vs.emplace_back(sv[0]->String(), Evaluate(sv[1]));
        else if (!v->SubList() && v->String())
            vs.emplace_back(v->String(), v);
    }
    return vs;
}

RubiEvaluator::Dynamic::Dynamic(std::map<const LispString*, LispPtr>& values, const Values& vs) : values_(values)
{
    for (const auto& [name, value] : vs) {
        const auto it = values_.find(name);
        saved_.emplace_back(name, it == values_.end() ? std::nullopt : std::optional<LispPtr>(it->second));
        values_[name] = value;
    }
}

RubiEvaluator::Dynamic::~Dynamic()
{
    for (auto it = saved_.rbegin(); it != saved_.rend(); ++it) {
        if (it->second)
            values_[it->first] = *it->second;
        else
            values_.erase(it->first);
    }
}

// the body of With or Module with its locals put in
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
        LispPtr local = Fresh(*name);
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
    {
        const Unlimited unlimited(work_);
        env_.iEvaluator->Eval(env_, r, c);
    }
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
            // MaxEvalDepth needn't be below what the stack allows
            CheckStack();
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
    work_.step();

    const LispString* h = (*sub)->String();
    // a value put in by substitution, evaluated already
    if (h == Evaluated_) {
        const LispPtr* v = &(*sub)->Nixed();
        if (*v && !(*v)->Nixed())
            return *v;
    }
    const Args as = arguments(e);
    // the arguments evaluated, Sequence(...) spliced in; the first held
    auto evaluated = [&](bool holdFirst) {
        Args xs;
        for (std::size_t i = 0; i < as.size(); ++i) {
            if (holdFirst && i == 0) {
                xs.push_back(as[0]);
                continue;
            }
            const LispPtr v = Evaluate(as[i]);
            if (headName(v) == Sequence_) {
                const Args vs = arguments(v);
                xs.insert(xs.end(), vs.begin(), vs.end());
            } else {
                xs.push_back(v);
            }
        }
        return xs;
    };

    if (!h) {
        const Args xs = evaluated(false);
        if (headName(*sub) == Function_)
            return function(*sub, xs);
        return Call(Evaluate(*sub), xs);
    }

    // held arguments. Condition is HoldAll in Mathematica, yet its pattern
    // is evaluated afterwards: MatchQ(u, a_.*v_^Expon(u, x) /; test) has the
    // exponent's value in the pattern
    if (h == Condition_ && as.size() == 2)
        return call(h, {Evaluate(as[0]), as[1]});
    if (h == Condition_ || h == Hold_ || h == Function_ || h == HoldForm_ || h == Defer_ || h == Unevaluated_)
        return e;
    if (auto r = construct(h, as, e))
        return *r;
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
    if ((h == With_ || h == Module_) && as.size() == 2 && headName(as[0]) == List_)
        return Evaluate(scope(h, as[0], as[1]));
    // Block's locals keep their names and are scoped dynamically: what the
    // body calls sees their values too (FunctionOfExponentialTest sets
    // $base$ for FunctionOfExponential; #537)
    if (h == Block_ && as.size() == 2 && headName(as[0]) == List_) {
        const Dynamic d(values_, blockValues(as[0]));
        return Evaluate(as[1]);
    }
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

    return apply(h, evaluated(h == ReapList_));
}

LispPtr RubiEvaluator::Call(const LispPtr& f, const Args& xs)
{
    if (!f->SubList() && f->String())
        return apply(f->String(), xs);
    if (headName(f) == Function_)
        return function(f, xs);
    return call(f, xs);
}

// h(xs), the arguments evaluated
LispPtr RubiEvaluator::apply(const LispString* h, const Args& xs)
{
    // a symbol whose value is a function: f = Function(...); f(x)
    {
        const auto it = values_.find(h);
        const LispPtr* v = it != values_.end() ? &it->second : RubiValueOf(env_, h);
        if (v && ((*v)->SubList() || (*v)->String() != h))
            return Call(*v, xs);
    }
    if (h == Sow_ && !xs.empty()) {
        if (!sown_.empty())
            sown_.back().push_back(xs[0]);
        return xs[0];
    }
    if (h == Not_ && xs.size() == 1) {
        if (isTrue(xs[0]) || isFalse(xs[0]))
            return boolean(isFalse(xs[0]));
        return call(h, xs);
    }
    if (h == TrueQ_ && xs.size() == 1)
        return boolean(isTrue(xs[0]));
    // SameQ(e1, e2, ...): all the same; UnsameQ(e1, e2, ...): no two the same
    if (h == SameQ_) {
        for (std::size_t i = 1; i < xs.size(); ++i)
            if (!RubiSame(xs[0], xs[i]))
                return boolean(false);
        return boolean(true);
    }
    if (h == UnsameQ_) {
        for (std::size_t i = 0; i < xs.size(); ++i)
            for (std::size_t j = i + 1; j < xs.size(); ++j)
                if (RubiSame(xs[i], xs[j]))
                    return boolean(false);
        return boolean(true);
    }
    if (h == MatchQ_ && xs.size() == 2)
        return boolean(Match(xs[1], xs[0], [&](const Bindings&) { return true; }));
    if (h == Plus_ || h == Times_ || h == Power_) {
        // arithmetic threads over lists, as Mathematica's Listable
        // functions do: Times({1, 2}, {a, b}) is {a, 2*b}
        std::size_t n = 0;
        bool lists = false;
        for (const LispPtr& x : xs)
            if (headName(x) == List_) {
                const std::size_t m = arguments(x).size();
                if (lists && m != n)
                    return call(h, xs);
                lists = true;
                n = m;
            }
        if (lists) {
            Args ys;
            for (std::size_t i = 0; i < n; ++i) {
                Args zs;
                for (const LispPtr& x : xs)
                    zs.push_back(headName(x) == List_ ? arguments(x)[i] : x);
                ys.push_back(apply(h, zs));
            }
            return call(List_, ys);
        }
    }
    if (h == Plus_ || h == Times_ || h == Power_ || h == Rational_ || h == Complex_) {
        LispPtr r;
        // the arguments are evaluated, so canonical already
        RubiCanonicalCall(env_, r, h, xs);
        return r;
    }
    if (h == List_)
        return call(h, xs);
    if (auto r = RubiBuiltin(env_, *this, h, xs))
        return *r;
    if (RubiHasRules(env_, h)) {
        // a held argument isn't evaluated: its value mustn't be marked so
        struct Marking {
            bool& flag;
            bool saved;
            Marking(bool& f, bool v) : flag(f), saved(f) { flag = v; }
            ~Marking() { flag = saved; }
        } marking(markValues_, h != ReapList_);
        if (auto r = RubiDispatch(env_, *this, call(h, xs)))
            return *r;
    }
    return delegate(h, xs);
}

// ------------------------------------------------- language constructs

namespace {

// e with the slots #n of Function(body) filled in, not those of a nested
// Function
LispPtr slots(const LispPtr& e, const Args& xs, const LispString* Function_, const LispString* Slot_)
{
    LispPtr* sub = e->SubList();
    if (!sub || !*sub)
        return e;
    const LispString* h = headName(e);
    if (h == Function_)
        return e;
    const Args es = elements(e);
    if (h == Slot_ && es.size() == 2 && !es[1]->SubList()) {
        const std::string& n = *es[1]->String();
        const std::size_t k = n.size() < 6 && !n.empty() && std::isdigit(static_cast<unsigned char>(n[0])) ? std::stoul(n) : 0;
        if (k >= 1 && k <= xs.size())
            return xs[k - 1];
        return e;
    }
    Args ys;
    for (const LispPtr& x : es)
        ys.push_back(slots(x, xs, Function_, Slot_));
    return list(ys);
}

} // namespace

// a pure function applied to evaluated arguments
LispPtr RubiEvaluator::function(const LispPtr& f, const Args& xs)
{
    const Args fa = arguments(f);
    if (fa.size() == 1)
        return Evaluate(slots(fa[0], xs, Function_, Slot_));
    if (fa.size() < 2)
        return call(f, xs);
    Args params = headName(fa[0]) == List_ ? arguments(fa[0]) : Args{fa[0]};
    Bindings b;
    for (std::size_t i = 0; i < params.size() && i < xs.size(); ++i)
        if (!params[i]->SubList())
            b.push_back(RubiMatcher::Binding{params[i]->String(), xs[i]});
    return Evaluate(Substitute(fa[1], b));
}

// run body for each value of an iterator {n}, {i, max}, {i, min, max} or
// {i, min, max, step} with integer bounds; false when it is none of these
bool RubiEvaluator::iterate(const LispPtr& spec, const std::function<void(const Bindings&)>& body)
{
    if (headName(spec) != List_)
        return false;
    const Args s = arguments(spec);
    Args bounds;
    for (std::size_t i = s.size() == 1 ? 0 : 1; i < s.size(); ++i)
        bounds.push_back(Evaluate(s[i]));
    auto integer = [this](const LispPtr& x) -> std::optional<long long> {
        if (x->SubList() || !x->String())
            return std::nullopt;
        const BigNumber* n = x->Number(env_.Precision());
        if (!n || !n->IsInt() || x->String()->size() > 15)
            return std::nullopt;
        return std::stoll(*x->String());
    };
    // the bounds: integers, or a rational upper bound, which counts as the
    // largest integer at most it, as Mathematica runs up to it (#498)
    std::vector<long long> v;
    for (std::size_t i = 0; i < bounds.size(); ++i) {
        auto n = integer(bounds[i]);
        const bool upper = bounds.size() == 1 || i == 1;
        if (!n && upper && headName(bounds[i]) == Rational_) {
            const Args pq = arguments(bounds[i]);
            auto p = integer(pq[0]), q = integer(pq[1]);
            if (p && q && *q > 0)
                n = *p >= 0 ? *p / *q : -((-*p + *q - 1) / *q);
        }
        if (!n)
            return false;
        v.push_back(*n);
    }
    if (v.size() == 3 && v[2] < 0 && headName(bounds[1]) == Rational_)
        return false;
    long long from = 1, to = 0, step = 1;
    if (v.size() == 1)
        to = v[0];
    else if (v.size() == 2 || v.size() == 3) {
        from = v[0];
        to = v[1];
        if (v.size() == 3)
            step = v[2];
    } else
        return false;
    if (s.size() > 1 && s[0]->SubList())
        return false;
    if (step == 0 || (to - from) / step > 1000000)
        throw LispErrGeneric("Rubi: too many iterations");
    for (long long k = from; step > 0 ? k <= to : k >= to; k += step) {
        Bindings b;
        if (s.size() > 1)
            b.push_back(RubiMatcher::Binding{s[0]->String(), LispPtr(LispAtom::New(env_, std::to_string(k)))});
        body(b);
    }
    return true;
}

// TimeConstrained(expr, t, failexpr): expr, or failexpr (Mathematica's
// $Aborted without it) once evaluating expr has done the work of t seconds.
// Rubi limits Simp, SmartSimplify, FixSimplify, TogetherSimplify and
// ContentFactor so ($TimeLimit is 5 s): a FixSimplify rule tries every split
// of a long sum, and Mathematica gives up after $TimeLimit/3 s (#689)
LispPtr RubiEvaluator::timeConstrained(const Args& as)
{
    // calls evaluated per second, roughly, by the engine on a 2025 machine
    constexpr double PerSecond = 2.5e5;
    // the seconds, a number or Rational(p, q)
    auto number = [&](const LispPtr& v) -> double {
        BigNumber* n = !v->SubList() ? v->Number(env_.Precision()) : nullptr;
        return n ? n->Double() : 0;
    };
    double seconds = 0;
    if (as.size() >= 2) {
        const LispPtr t = Evaluate(as[1]);
        const Args pq = arguments(t);
        seconds = headName(t) == Rational_ && pq.size() == 2 ? number(pq[0]) / number(pq[1]) : number(t);
    }
    if (!(seconds > 0))
        return Evaluate(as[0]);
    const auto budget = static_cast<std::uint64_t>(std::min(seconds * PerSecond, 1e15));
    const std::size_t level = work_.limits.size();
    work_.push(work_.count + budget);
    try {
        LispPtr r = Evaluate(as[0]);
        work_.pop();
        return r;
    } catch (const RubiTimeout& x) {
        work_.pop();
        if (x.level != level)
            throw;
    } catch (...) {
        work_.pop();
        throw;
    }
    return as.size() >= 3 ? Evaluate(as[2]) : LispPtr(LispAtom::New(env_, "$Aborted"));
}

// the constructs that hold some of their arguments
std::optional<LispPtr> RubiEvaluator::construct(const LispString* h, const Args& as, const LispPtr& e)
{
    const LispPtr null(LispAtom::New(env_, *Null_));
    if (h == RuleDelayed_ && as.size() == 2)
        return call(h, {Evaluate(as[0]), as[1]});
    if (h == Catch_ && as.size() == 1) {
        try {
            return Evaluate(as[0]);
        } catch (const RubiThrow& t) {
            return t.value;
        }
    }
    if (h == Throw_ && as.size() == 1)
        throw RubiThrow{Evaluate(as[0])};
    if (h == Return_ && as.size() <= 1)
        throw RubiReturn{as.empty() ? null : Evaluate(as[0])};
    if (h == TimeConstrained_ && !as.empty())
        return timeConstrained(as);
    if (h == Print_)
        return null;
    if (h == Do_ && as.size() >= 2) {
        try {
            // nested iterators: the first is the outermost, and later ones
            // may use its variable
            std::function<bool(const Bindings&, std::size_t)> loop = [&](const Bindings& outer, std::size_t i) -> bool {
                if (i == as.size()) {
                    Evaluate(Substitute(as[0], outer));
                    return true;
                }
                return iterate(Substitute(as[i], outer), [&](const Bindings& b) {
                    Bindings all = outer;
                    all.insert(all.end(), b.begin(), b.end());
                    if (!loop(all, i + 1))
                        throw LispErrGeneric("Rubi: Do with an iterator it can't run");
                });
            };
            if (!loop(Bindings{}, 1))
                return e;
        } catch (const RubiReturn& r) {
            return r.value;
        }
        return null;
    }
    if (h == While_ && (as.size() == 1 || as.size() == 2)) {
        try {
            for (long n = 0; isTrue(Evaluate(as[0])); ++n) {
                if (n > 10000000)
                    throw LispErrGeneric("Rubi: While does not end");
                if (as.size() == 2)
                    Evaluate(as[1]);
            }
        } catch (const RubiReturn& r) {
            return r.value;
        }
        return null;
    }
    if (h == Switch_ && as.size() >= 3 && as.size() % 2 == 1) {
        const LispPtr v = Evaluate(as[0]);
        for (std::size_t i = 1; i + 1 < as.size(); i += 2)
            if (Match(as[i], v, [](const Bindings&) { return true; }))
                return Evaluate(as[i + 1]);
        Args ys{v};
        ys.insert(ys.end(), as.begin() + 1, as.end());
        return call(h, ys);
    }
    if ((h == Sum_ || h == Product_) && as.size() == 2) {
        Args terms;
        // the iterator is scoped dynamically, as with Block in Mathematica:
        // a value that the body reaches through a symbol (Sum(u, {k, 1, 3})
        // with u set to an expression in k) gets k's value too (#498)
        if (!iterate(as[1], [&](const Bindings& b) {
                const LispPtr t = Evaluate(Substitute(as[0], b));
                const LispPtr u = Substitute(t, b);
                terms.push_back(RubiSame(u, t) ? t : Evaluate(u));
            }))
            return call(h, {as[0], as[1]});
        LispPtr r;
        RubiCanonical(env_, r, call(h == Sum_ ? Plus_ : Times_, terms));
        return r;
    }
    if (h == Reap_ && as.size() == 1) {
        sown_.emplace_back();
        LispPtr r;
        try {
            r = Evaluate(as[0]);
        } catch (...) {
            sown_.pop_back();
            throw;
        }
        const Args got = sown_.back();
        sown_.pop_back();
        return call(List_, {r, got.empty() ? call(List_, {}) : call(List_, {call(List_, got)})});
    }
    if (h == AppendTo_ && as.size() == 2 && !as[0]->SubList()) {
        LispPtr s = as[0];
        // a Module local has been renamed; its value is under the new name
        const LispPtr current = Evaluate(s);
        const LispPtr x = Evaluate(as[1]);
        Args es = elements(current);
        if (es.empty())
            return std::nullopt;
        es.push_back(x);
        const LispPtr v = list(es);
        values_[s->String()] = v;
        return v;
    }
    return std::nullopt;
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
    try {
        RESULT = evaluator.Evaluate(ARGUMENT(1))->Copy();
    } catch (const RubiThrow&) {
        throw LispErrGeneric("Rubi: Throw without a Catch");
    } catch (const RubiReturn& r) {
        RESULT = r.value->Copy();
    }
}

// RubiWork(): the calls the engine has evaluated in this environment, the
// work TimeConstrained limits (#689)
void LispRubiWork(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = LispAtom::New(aEnvironment, std::to_string(workOf(aEnvironment).count));
}

// RubiApply(lhs, rhs, expression): {result} when the rule lhs :> rhs
// applies to expression, {} when it does not
void LispRubiApply(LispEnvironment& aEnvironment, int aStackTop)
{
    RubiEvaluator evaluator(aEnvironment);
    std::optional<LispPtr> r;
    try {
        r = evaluator.Apply(ARGUMENT(1), ARGUMENT(2), ARGUMENT(3));
    } catch (const RubiThrow&) {
        throw LispErrGeneric("Rubi: Throw without a Catch");
    }
    Args xs{LispPtr(aEnvironment.iList->Copy())};
    if (r)
        xs.push_back(*r);
    RESULT = list(xs);
}
