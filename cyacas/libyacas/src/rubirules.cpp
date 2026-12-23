// Rule files, the rule store and dispatch for the Rubi engine; see
// yacas/rubirules.h.

#include "yacas/rubirules.h"

#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/platfileio.h"
#include "yacas/rubicanonical.h"
#include "yacas/rubieval.h"
#include "yacas/rubipolynomial.h"
#include "yacas/standard.h"

#include <algorithm>
#include <cstdint>
#include <cctype>
#include <fstream>
#include <chrono>
#include <cstdio>
#include <map>
#include <memory>
#include <sstream>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#define RESULT aEnvironment.iStack[aStackTop]
#define ARGUMENT(i) aEnvironment.iStack[aStackTop + i]

namespace {

using Args = std::vector<LispPtr>;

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

// ================================================================ FullForm

class Reader {
public:
    Reader(LispEnvironment& env, const std::string& text) : env_(env), s_(text) {}

    bool atEnd()
    {
        skip();
        return i_ >= s_.size();
    }

    LispPtr read()
    {
        skip();
        LispPtr e = primary();
        for (;;) {
            skip();
            if (peek() != '[')
                return e;
            ++i_;
            Args xs{e};
            skip();
            if (peek() != ']') {
                xs.push_back(read());
                skip();
                while (peek() == ',') {
                    ++i_;
                    xs.push_back(read());
                    skip();
                }
            }
            expect(']');
            e = list(xs);
        }
    }

private:
    char peek() const { return i_ < s_.size() ? s_[i_] : '\0'; }

    [[noreturn]] void fail(const std::string& what) const
    {
        throw LispErrGeneric("RubiFromFullForm: " + what + " at character " + std::to_string(i_ + 1));
    }

    void expect(char c)
    {
        skip();
        if (peek() != c)
            fail(std::string("expected ") + c);
        ++i_;
    }

    // white space and (* nested *) comments
    void skip()
    {
        for (;;) {
            while (i_ < s_.size() && std::isspace(static_cast<unsigned char>(s_[i_])))
                ++i_;
            if (s_.compare(i_, 2, "(*") != 0)
                return;
            int depth = 0;
            do {
                if (s_.compare(i_, 2, "(*") == 0) {
                    ++depth;
                    i_ += 2;
                } else if (s_.compare(i_, 2, "*)") == 0) {
                    --depth;
                    i_ += 2;
                } else if (i_ < s_.size()) {
                    ++i_;
                } else {
                    fail("unterminated comment");
                }
            } while (depth > 0);
        }
    }

    static bool symbolChar(char c)
    {
        return std::isalnum(static_cast<unsigned char>(c)) || c == '$' || c == '`' || c == '\'';
    }

    LispPtr primary()
    {
        const char c = peek();
        const std::size_t start = i_;
        if (c == '"') {
            ++i_;
            while (i_ < s_.size() && s_[i_] != '"')
                i_ += s_[i_] == '\\' ? 2 : 1;
            if (i_ >= s_.size())
                fail("unterminated string");
            ++i_;
            return LispPtr(LispAtom::New(env_, s_.substr(start, i_ - start)));
        }
        if (std::isdigit(static_cast<unsigned char>(c)) || c == '.'
            || ((c == '-' || c == '+') && i_ + 1 < s_.size()
                && (std::isdigit(static_cast<unsigned char>(s_[i_ + 1])) || s_[i_ + 1] == '.'))) {
            std::string number(1, c);
            ++i_;
            while (std::isdigit(static_cast<unsigned char>(peek())) || peek() == '.')
                number += s_[i_++];
            if (s_.compare(i_, 2, "*^") == 0) {
                i_ += 2;
                number += 'e';
                if (peek() == '-' || peek() == '+')
                    number += s_[i_++];
                while (std::isdigit(static_cast<unsigned char>(peek())))
                    number += s_[i_++];
            }
            if (!IsNumber(number, true))
                fail("bad number " + number);
            return LispPtr(LispAtom::New(env_, number));
        }
        if (std::isalpha(static_cast<unsigned char>(c)) || c == '$') {
            while (symbolChar(peek()))
                ++i_;
            return LispPtr(LispAtom::New(env_, s_.substr(start, i_ - start)));
        }
        fail(c ? std::string("unexpected ") + c : "unexpected end");
    }

    LispEnvironment& env_;
    const std::string& s_;
    std::size_t i_ = 0;
};

// =================================================================== store

struct Rule {
    long order;
    std::string name;
    LispPtr lhs;
    LispPtr rhs;
    std::vector<const LispString*> needs;
    // the left-hand side and conditions, as text: a rule with the same
    // replaces this one (#565)
    std::string definition;
    unsigned long hits = 0;
    // with timing on (RubiTiming): tries, and seconds spent in failed and in
    // successful ones, nested evaluation included
    unsigned long tries = 0;
    double failed = 0;
    double applied = 0;
    // whether Rubi counts it as a step (#542)
    bool step = true;
};

// whether a rule holds what makes Rubi's ModifyRule leave it uncounted:
// ShowStep, Identity, DeactivateTrig, Defer[Int], Unintegrable,
// CannotIntegrate or Preprocess (#542)
bool uncounted(LispEnvironment& env, const LispPtr& e)
{
    if (!e->SubList()) {
        static const char* const names[] = {"ShowStep",     "Identity",        "DeactivateTrig",
                                            "Unintegrable", "CannotIntegrate", "Preprocess"};
        for (const char* s : names)
            if (e->String() == env.HashTable().LookUp(s))
                return true;
        return false;
    }
    const Args es = elements(e);
    if (es.size() == 2 && !es[0]->SubList() && es[0]->String() == env.HashTable().LookUp("Defer") &&
        !es[1]->SubList() && es[1]->String() == env.HashTable().LookUp("Int"))
        return true;
    return std::any_of(es.begin(), es.end(), [&](const LispPtr& a) { return uncounted(env, a); });
}

using Rules = std::vector<std::shared_ptr<Rule>>;

struct Pending {
    std::string file;
    std::vector<const LispString*> triggers;
};

struct RuleSet {
    // replaced, not changed, when rules are added: a dispatch in progress
    // keeps going through the rules it started with
    std::shared_ptr<const Rules> rules = std::make_shared<Rules>();
    std::vector<Pending> pending;
};

using Store = std::map<const LispString*, RuleSet>;

Store& storeOf(LispEnvironment& env)
{
    static std::map<const LispEnvironment*, Store> stores;
    return stores[&env];
}

// what RubiTrackSteps asked for: which function's rules count as steps,
// the limit, the log, and the memo table of that function's results
struct Tracking {
    const LispString* f = nullptr;
    long limit = 0;
    bool log = false;
    // the rules applied, and how many of them Rubi doesn't count (#538)
    long steps = 0;
    long hidden = 0;
    std::vector<std::pair<std::string, LispPtr>> entries;
    // by the expression's text: the result (none when no rule applied), the
    // steps it took and how many of them were hidden, if it was computed
    // while steps counted
    struct Memo {
        std::optional<LispPtr> result;
        long steps;
        long hidden;
        bool counted;
    };
    std::unordered_map<std::string, Memo> memo;
    // RubiTiming(True): rules time their tries
    bool timing = false;
};

Tracking& trackingOf(LispEnvironment& env)
{
    static std::map<const LispEnvironment*, Tracking> tracking;
    return tracking[&env];
}

// whether Rubi counts the steps now: not while $StepCounter has a value
// other than an integer, as it has in IntHide's Block (#538)
bool counting(LispEnvironment& env, const RubiEvaluator& ev)
{
    const LispString* s = env.HashTable().LookUp("$StepCounter");
    const LispPtr* v = ev.Value(s);
    if (!v)
        v = RubiValueOf(env, s);
    if (!v || (!(*v)->SubList() && (*v)->String() == s))
        return true;
    const BigNumber* n = (*v)->Number(env.Precision());
    return n && n->IsInt();
}

// n rules applied, hidden of them not counted
void countSteps(Tracking& t, long n, long hidden = 0)
{
    t.steps += n;
    t.hidden += hidden;
    if (t.limit > 0 && t.steps > t.limit)
        throw LispErrGeneric("Rubi: more than " + std::to_string(t.limit) + " steps");
}

// the text of an expression, as the memo table's key
void key(const LispPtr& e, std::string& out)
{
    if (LispPtr* sub = e->SubList()) {
        out += '(';
        for (LispIterator it(*sub); it.getObj(); ++it) {
            key(*it, out);
            out += ' ';
        }
        out += ')';
    } else if (const LispString* s = e->String()) {
        out += *s;
    } else {
        out += "#" + std::to_string(reinterpret_cast<std::uintptr_t>(e.ptr()));
    }
}

// the values RubiValue records give symbols
std::map<const LispString*, LispPtr>& valuesOf(LispEnvironment& env)
{
    static std::map<const LispEnvironment*, std::map<const LispString*, LispPtr>> values;
    return values[&env];
}

struct Names {
    const LispString *Optional, *Pattern, *Condition, *Blank, *BlankSequence, *BlankNullSequence, *Plus, *Times, *Power, *Rational, *Complex, *RubiRule,
        *RubiValue, *With, *Module, *Block;

    explicit Names(LispEnvironment& env)
    {
        auto name = [&env](const char* s) { return env.HashTable().LookUp(s); };
        Optional = name("Optional");
        Pattern = name("Pattern");
        Condition = name("Condition");
        Blank = name("Blank");
        BlankSequence = name("BlankSequence");
        BlankNullSequence = name("BlankNullSequence");
        Plus = name("Plus");
        Times = name("Times");
        Power = name("Power");
        Rational = name("Rational");
        Complex = name("Complex");
        RubiRule = name("RubiRule");
        RubiValue = name("RubiValue");
        With = name("With");
        Module = name("Module");
        Block = name("Block");
    }
};

// the text of a rule's left-hand side and conditions, by which Mathematica
// tells definitions apart: the condition after /; and those of the With,
// Module and Block at the top of the right-hand side, with their variables
// (#565)
std::string definitionOf(const Names& n, const LispPtr& lhs, LispPtr rhs)
{
    std::string out;
    key(lhs, out);
    std::string chain;
    std::size_t conditions = 0;
    for (;;) {
        const LispString* h = rhs->SubList() ? headName(rhs) : nullptr;
        const Args as = arguments(rhs);
        if (h == n.Condition && as.size() == 2) {
            chain += " /; ";
            key(as[1], chain);
            conditions = chain.size();
            rhs = as[0];
        } else if ((h == n.With || h == n.Module || h == n.Block) && as.size() == 2) {
            chain += " " + std::string(*h) + " ";
            key(as[0], chain);
            rhs = as[1];
        } else {
            break;
        }
    }
    // a With without a condition is part of the body
    return out + chain.substr(0, conditions);
}

// the functions that anything p matches contains (see Prefilter)
void required(const Names& n, const LispPtr& p, std::vector<const LispString*>& out)
{
    if (!p->SubList())
        return;
    const LispString* h = headName(p);
    const Args as = arguments(p);
    if (h == n.Optional || h == n.Blank || h == n.BlankSequence || h == n.BlankNullSequence || h == n.Rational
        || h == n.Complex)
        return;
    if (h == n.Pattern) {
        if (as.size() == 2)
            required(n, as[1], out);
        return;
    }
    if (h == n.Condition) {
        if (!as.empty())
            required(n, as[0], out);
        return;
    }
    if (h && h != n.Plus && h != n.Times && h != n.Power && std::find(out.begin(), out.end(), h) == out.end())
        out.push_back(h);
    for (std::size_t i = 0; i < as.size(); ++i) {
        if (headName(as[i]) == n.Optional)
            continue;
        required(n, as[i], out);
    }
}

void heads(const LispPtr& e, std::unordered_set<const LispString*>& out)
{
    if (!e->SubList())
        return;
    if (const LispString* h = headName(e))
        out.insert(h);
    for (const LispPtr& a : elements(e))
        heads(a, out);
}

std::string readFile(LispEnvironment& env, const std::string& name)
{
    const std::string path = InternalFindFile(name, env.iInputDirectories);
    std::ifstream in(path.empty() ? name : path);
    if (!in)
        throw LispErrFileNotFound();
    std::ostringstream text;
    text << in.rdbuf();
    return text.str();
}

std::string unquote(const LispPtr& e)
{
    const LispString* s = e->String();
    if (!s || s->size() < 2 || (*s)[0] != '"')
        throw LispErrNotString();
    return InternalUnstringify(*s);
}

const LispString* symbol(const LispPtr& e)
{
    if (e->SubList() || !e->String())
        throw LispErrInvalidArg();
    return e->String();
}

// ================================================================ locals

// The local variables of With, Module and Function in a rule's right-hand
// side or a value get names no expression has (x becomes x$), as
// Mathematica renames them when a pattern variable's value would otherwise
// be captured: in With({f = g(u)}, h(f, u)) with u = e + f*x, the
// integrand's f must stay f. The values of With's and Module's locals are
// outside the scope, and keep their names. Iterators of Sum, Product and Do
// are not renamed: Mathematica scopes them dynamically, like Block, and a
// rule's Module may compute a value in k for Sum(u, {k, ...}) to use (#498).
class Renamer {
public:
    explicit Renamer(LispEnvironment& env) : env_(env)
    {
        auto name = [&env](const char* s) { return env.HashTable().LookUp(s); };
        With_ = name("With");
        Module_ = name("Module");
        Function_ = name("Function");
        List_ = name("List");
        Set_ = name("Set");
    }

    LispPtr operator()(const LispPtr& e)
    {
        if (!e->SubList())
            return e;
        Args es = elements(e);
        if (es.empty())
            return e;
        const LispString* h = headName(e);
        if ((h == With_ || h == Module_) && es.size() == 3 && headName(es[1]) == List_) {
            Map m;
            Args spec{es[1]->SubList() ? elements(es[1])[0] : es[1]};
            for (const LispPtr& v : arguments(es[1])) {
                if (headName(v) == Set_ && arguments(v).size() == 2 && !arguments(v)[0]->SubList()) {
                    const Args sv = arguments(v);
                    spec.push_back(list({elements(v)[0], local(m, sv[0]), (*this)(sv[1])}));
                } else if (!v->SubList() && v->String()) {
                    spec.push_back(local(m, v));
                } else {
                    spec.push_back((*this)(v));
                }
            }
            return list({es[0], list(spec), (*this)(rename(es[2], m))});
        }
        if (h == Function_ && es.size() == 3) {
            Map m;
            LispPtr params;
            if (!es[1]->SubList() && es[1]->String()) {
                params = local(m, es[1]);
            } else if (headName(es[1]) == List_) {
                Args ps{elements(es[1])[0]};
                for (const LispPtr& v : arguments(es[1]))
                    ps.push_back(!v->SubList() && v->String() ? local(m, v) : v);
                params = list(ps);
            } else {
                return list({es[0], es[1], (*this)(es[2])});
            }
            return list({es[0], params, (*this)(rename(es[2], m))});
        }
        for (std::size_t i = 0; i < es.size(); ++i)
            es[i] = (*this)(es[i]);
        return list(es);
    }

private:
    using Map = std::vector<std::pair<const LispString*, LispPtr>>;

    LispPtr local(Map& m, const LispPtr& v)
    {
        LispPtr r(LispAtom::New(env_, *v->String() + "$"));
        m.emplace_back(v->String(), r);
        return r;
    }

    static LispPtr rename(const LispPtr& e, const Map& m)
    {
        if (m.empty())
            return e;
        if (!e->SubList()) {
            for (auto it = m.rbegin(); it != m.rend(); ++it)
                if (it->first == e->String())
                    return it->second;
            return e;
        }
        Args es = elements(e);
        for (LispPtr& x : es)
            x = rename(x, m);
        return es.empty() ? e : list(es);
    }

    LispEnvironment& env_;
    const LispString *With_, *Module_, *Function_, *List_, *Set_;
};

} // namespace

LispPtr RubiFromFullForm(LispEnvironment& aEnvironment, const std::string& aText)
{
    Reader reader(aEnvironment, aText);
    LispPtr e = reader.read();
    if (!reader.atEnd())
        throw LispErrGeneric("RubiFromFullForm: text after the expression");
    return e;
}

std::size_t RubiDefineRules(LispEnvironment& aEnvironment, const std::string& aText)
{
    const Names n(aEnvironment);
    Store& store = storeOf(aEnvironment);
    std::map<const LispString*, Rules> added;
    // results remembered may not hold with the new rules
    trackingOf(aEnvironment).memo.clear();
    RubiForgetRemembered(aEnvironment);

    Reader reader(aEnvironment, aText);
    Renamer renamer(aEnvironment);
    std::size_t count = 0;
    while (!reader.atEnd()) {
        const LispPtr record = reader.read();
        const Args as = arguments(record);
        if (headName(record) == n.RubiValue && as.size() == 2 && !as[0]->SubList()) {
            RubiCanonical(aEnvironment, valuesOf(aEnvironment)[as[0]->String()], renamer(as[1]));
            continue;
        }
        if (headName(record) != n.RubiRule || as.size() != 4)
            throw LispErrGeneric("RubiDefineRules: expected RubiRule[order, name, lhs, rhs] or RubiValue[symbol, value]");
        const BigNumber* order = as[0]->Number(aEnvironment.Precision());
        if (as[0]->SubList() || !order || !order->IsInt())
            throw LispErrGeneric("RubiDefineRules: the order is not an integer");

        auto rule = std::make_shared<Rule>();
        rule->order = std::stol(*as[0]->String());
        rule->name = unquote(as[1]);
        RubiCanonical(aEnvironment, rule->lhs, as[2]);
        rule->rhs = renamer(as[3]);
        rule->definition = definitionOf(n, rule->lhs, as[3]);
        const LispString* f = headName(rule->lhs);
        if (!f)
            throw LispErrGeneric("RubiDefineRules: the left-hand side of " + rule->name + " is not a call");
        for (const LispPtr& a : arguments(rule->lhs))
            required(n, a, rule->needs);
        rule->step = !uncounted(aEnvironment, rule->lhs) && !uncounted(aEnvironment, rule->rhs);
        added[f].push_back(rule);
        ++count;
    }

    for (auto& [f, rules] : added) {
        RuleSet& set = store[f];
        auto merged = std::make_shared<Rules>(*set.rules);
        merged->insert(merged->end(), rules.begin(), rules.end());
        std::stable_sort(merged->begin(), merged->end(),
                         [](const auto& a, const auto& b) { return a->order < b->order; });
        // a rule with the left-hand side and conditions of one before it
        // takes that one's place, as a redefinition in Mathematica (#565)
        auto kept = std::make_shared<Rules>();
        std::unordered_map<std::string, std::size_t> at;
        for (const auto& r : *merged) {
            const auto [it, fresh] = at.emplace(r->definition, kept->size());
            if (fresh) {
                kept->push_back(r);
                continue;
            }
            auto replacement = std::make_shared<Rule>(*r);
            replacement->order = (*kept)[it->second]->order;
            (*kept)[it->second] = replacement;
        }
        set.rules = kept;
    }
    return count;
}

const LispPtr* RubiValueOf(LispEnvironment& aEnvironment, const LispString* aSymbol)
{
    const auto& values = valuesOf(aEnvironment);
    const auto it = values.find(aSymbol);
    return it == values.end() ? nullptr : &it->second;
}

bool RubiHasRules(LispEnvironment& aEnvironment, const LispString* f)
{
    const Store& store = storeOf(aEnvironment);
    const auto it = store.find(f);
    return it != store.end() && (!it->second.rules->empty() || !it->second.pending.empty());
}

std::optional<LispPtr> RubiDispatch(LispEnvironment& aEnvironment, RubiEvaluator& aEvaluator,
                                    const LispPtr& aExpression)
{
    const LispString* f = headName(aExpression);
    Store& store = storeOf(aEnvironment);
    const auto it = store.find(f);
    if (it == store.end())
        return std::nullopt;

    Tracking& t = trackingOf(aEnvironment);
    const bool tracked = f == t.f;
    const bool memo = tracked && !t.log;
    const bool counted = !tracked || counting(aEnvironment, aEvaluator);
    std::string k;
    if (memo) {
        key(aExpression, k);
        // a result computed while steps were hidden doesn't tell which of
        // its steps count
        if (const auto m = t.memo.find(k); m != t.memo.end() && (m->second.counted || !counted)) {
            countSteps(t, m->second.steps, counted ? m->second.hidden : m->second.steps);
            return m->second.result;
        }
    }
    const long before = t.steps;
    const long hiddenBefore = t.hidden;

    std::unordered_set<const LispString*> present;
    for (const LispPtr& a : arguments(aExpression))
        heads(a, present);

    // read the files this expression may need
    std::vector<std::string> files;
    auto& pending = it->second.pending;
    for (auto p = pending.begin(); p != pending.end();) {
        const bool needed = p->triggers.empty()
                            || std::any_of(p->triggers.begin(), p->triggers.end(),
                                           [&](const LispString* g) { return present.count(g) > 0; });
        if (needed) {
            files.push_back(p->file);
            p = pending.erase(p);
        } else {
            ++p;
        }
    }
    for (const std::string& file : files)
        RubiDefineRules(aEnvironment, readFile(aEnvironment, file));

    const std::shared_ptr<const Rules> rules = store[f].rules;
    std::optional<LispPtr> result;
    for (const auto& rule : *rules) {
        if (!std::all_of(rule->needs.begin(), rule->needs.end(),
                         [&](const LispString* g) { return present.count(g) > 0; }))
            continue;
        const auto step = [&] {
            if (!tracked)
                return;
            const bool shown = counted && rule->step;
            countSteps(t, 1, shown ? 0 : 1);
            if (t.log && shown)
                t.entries.emplace_back(rule->name, aExpression);
        };
        if (t.timing) {
            const auto start = std::chrono::steady_clock::now();
            result = aEvaluator.Apply(rule->lhs, rule->rhs, aExpression, step);
            const double seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
            ++rule->tries;
            (result ? rule->applied : rule->failed) += seconds;
        } else {
            result = aEvaluator.Apply(rule->lhs, rule->rhs, aExpression, step);
        }
        if (result) {
            ++rule->hits;
            break;
        }
    }
    // tracking may have changed meanwhile: a rule can call RubiTrackSteps
    if (memo && t.f == f && !t.log)
        t.memo[k] = {result, t.steps - before, t.hidden - hiddenBefore, counted};
    return result;
}

// ================================================================ builtins

// RubiFromFullForm(text)
void LispRubiFromFullForm(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = RubiFromFullForm(aEnvironment, unquote(ARGUMENT(1)));
}

// RubiDefineRules(text): the number of rules defined
void LispRubiDefineRules(LispEnvironment& aEnvironment, int aStackTop)
{
    RESULT = LispAtom::New(aEnvironment, std::to_string(RubiDefineRules(aEnvironment, unquote(ARGUMENT(1)))));
}

// RubiLoadRules(file): the number of rules defined
void LispRubiLoadRules(LispEnvironment& aEnvironment, int aStackTop)
{
    const std::string text = readFile(aEnvironment, unquote(ARGUMENT(1)));
    RESULT = LispAtom::New(aEnvironment, std::to_string(RubiDefineRules(aEnvironment, text)));
}

// RubiDeclareRules(file, f, {g, ...}): read file when f(...) with one of the
// g in it is first dispatched
void LispRubiDeclareRules(LispEnvironment& aEnvironment, int aStackTop)
{
    Pending p;
    p.file = unquote(ARGUMENT(1));
    const LispString* f = symbol(ARGUMENT(2));
    if (headName(ARGUMENT(3)) != aEnvironment.iList->String())
        throw LispErrNotList();
    for (const LispPtr& g : arguments(ARGUMENT(3)))
        p.triggers.push_back(symbol(g));
    storeOf(aEnvironment)[f].pending.push_back(p);
    RESULT = aEnvironment.iTrue->Copy();
}

// RubiRuleCount(f): the number of rules of f read so far
void LispRubiRuleCount(LispEnvironment& aEnvironment, int aStackTop)
{
    const Store& store = storeOf(aEnvironment);
    const auto it = store.find(symbol(ARGUMENT(1)));
    const std::size_t n = it == store.end() ? 0 : it->second.rules->size();
    RESULT = LispAtom::New(aEnvironment, std::to_string(n));
}

// RubiRuleHits(f): {{name, hits}, ...} for the rules of f that applied, in
// rule order
void LispRubiRuleHits(LispEnvironment& aEnvironment, int aStackTop)
{
    Args xs{LispPtr(aEnvironment.iList->Copy())};
    const Store& store = storeOf(aEnvironment);
    const auto it = store.find(symbol(ARGUMENT(1)));
    if (it != store.end())
        for (const auto& rule : *it->second.rules)
            if (rule->hits)
                xs.push_back(list({LispPtr(aEnvironment.iList->Copy()),
                                   LispPtr(LispAtom::New(aEnvironment, "\"" + rule->name + "\"")),
                                   LispPtr(LispAtom::New(aEnvironment, std::to_string(rule->hits)))}));
    RESULT = list(xs);
}

// RubiTiming(on): with True, rules time their tries from now on, from zero;
// with False, they stop
void LispRubiTiming(LispEnvironment& aEnvironment, int aStackTop)
{
    const LispPtr& a = ARGUMENT(1);
    const bool on = !a->SubList() && a->String() == aEnvironment.iTrue->String();
    if (!on && (a->SubList() || a->String() != aEnvironment.iFalse->String()))
        throw LispErrGeneric("RubiTiming: the argument is not True or False");
    if (on)
        for (auto& [f, set] : storeOf(aEnvironment))
            for (const auto& rule : *set.rules) {
                rule->tries = 0;
                rule->failed = rule->applied = 0;
            }
    trackingOf(aEnvironment).timing = on;
    RESULT = aEnvironment.iTrue->Copy();
}

// RubiRuleTimes(f): {{name, tries, seconds failed, seconds applied}, ...}
// for the rules of f tried since RubiTiming(True), the most time in failed
// tries first
void LispRubiRuleTimes(LispEnvironment& aEnvironment, int aStackTop)
{
    std::vector<std::shared_ptr<Rule>> tried;
    const Store& store = storeOf(aEnvironment);
    const auto it = store.find(symbol(ARGUMENT(1)));
    if (it != store.end())
        for (const auto& rule : *it->second.rules)
            if (rule->tries)
                tried.push_back(rule);
    std::stable_sort(tried.begin(), tried.end(), [](const auto& a, const auto& b) { return a->failed > b->failed; });
    auto number = [&](double x) {
        char buf[32];
        std::snprintf(buf, sizeof buf, "%.6f", x);
        return LispPtr(LispAtom::New(aEnvironment, buf));
    };
    Args xs{LispPtr(aEnvironment.iList->Copy())};
    for (const auto& rule : tried)
        xs.push_back(list({LispPtr(aEnvironment.iList->Copy()),
                           LispPtr(LispAtom::New(aEnvironment, "\"" + rule->name + "\"")),
                           LispPtr(LispAtom::New(aEnvironment, std::to_string(rule->tries))), number(rule->failed),
                           number(rule->applied)}));
    RESULT = list(xs);
}

// RubiClearRules(f): forget the rules of f, read and declared
void LispRubiClearRules(LispEnvironment& aEnvironment, int aStackTop)
{
    storeOf(aEnvironment).erase(symbol(ARGUMENT(1)));
    trackingOf(aEnvironment).memo.clear();
    RubiForgetRemembered(aEnvironment);
    RESULT = aEnvironment.iTrue->Copy();
}

// RubiTrackSteps(f, limit, log): count the rules of f that apply from now
// on, raise an error after limit of them (none for 0), log them when log is
// True, and remember f's results; RubiTrackSteps(False, 0, False) stops
void LispRubiTrackSteps(LispEnvironment& aEnvironment, int aStackTop)
{
    Tracking& t = trackingOf(aEnvironment);
    const bool timing = t.timing;
    t = Tracking();
    t.timing = timing;
    const LispPtr& f = ARGUMENT(1);
    if (!f->SubList() && f->String() != aEnvironment.iFalse->String())
        t.f = symbol(f);
    const BigNumber* limit = ARGUMENT(2)->Number(aEnvironment.Precision());
    if (ARGUMENT(2)->SubList() || !limit || !limit->IsInt() || limit->Sign() < 0)
        throw LispErrGeneric("RubiTrackSteps: the limit is not a nonnegative integer");
    t.limit = std::stol(*ARGUMENT(2)->String());
    t.log = !ARGUMENT(3)->SubList() && ARGUMENT(3)->String() == aEnvironment.iTrue->String();
    RESULT = aEnvironment.iTrue->Copy();
}

// RubiStepCount(): the steps since RubiTrackSteps
void LispRubiStepCount(LispEnvironment& aEnvironment, int aStackTop)
{
    const Tracking& t = trackingOf(aEnvironment);
    RESULT = LispAtom::New(aEnvironment, std::to_string(t.steps - t.hidden));
}

// RubiStepLog(): {{name, expression}, ...}, the steps since RubiTrackSteps
// with log True, in the order the rules applied
void LispRubiStepLog(LispEnvironment& aEnvironment, int aStackTop)
{
    Args xs{LispPtr(aEnvironment.iList->Copy())};
    for (const auto& [name, e] : trackingOf(aEnvironment).entries)
        xs.push_back(list({LispPtr(aEnvironment.iList->Copy()), LispPtr(LispAtom::New(aEnvironment, "\"" + name + "\"")),
                           e}));
    RESULT = list(xs);
}
