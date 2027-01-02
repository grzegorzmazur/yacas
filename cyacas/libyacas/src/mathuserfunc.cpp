#include "yacas/mathuserfunc.h"
#include "yacas/lispatom.h"
#include "yacas/lispeval.h"
#include "yacas/lispobject.h"
#include "yacas/patternclass.h"
#include "yacas/patterns.h"
#include "yacas/standard.h"
#include "yacas/substitute.h"

#include <algorithm>
#include <memory>
#include <optional>
#include <vector>

#define InternalEval aEnvironment.iEvaluator->Eval

bool BranchingUserFunction::BranchRule::Matches(LispEnvironment& aEnvironment,
                                                LispPtr* aArguments)
{
    LispPtr pred;
    InternalEval(aEnvironment, pred, iPredicate);
    return IsTrue(aEnvironment, pred);
}
int BranchingUserFunction::BranchRule::Precedence() const
{
    return iPrecedence;
}
LispPtr& BranchingUserFunction::BranchRule::Body()
{
    return iBody;
}

bool BranchingUserFunction::BranchRuleTruePredicate::Matches(
    LispEnvironment& aEnvironment, LispPtr* aArguments)
{
    return true;
}

bool BranchingUserFunction::BranchPattern::Matches(
    LispEnvironment& aEnvironment, LispPtr* aArguments)
{
    return iPatternClass->Matches(aEnvironment, aArguments);
}
int BranchingUserFunction::BranchPattern::Precedence() const
{
    return iPrecedence;
}
LispPtr& BranchingUserFunction::BranchPattern::Body()
{
    return iBody;
}

BranchingUserFunction::BranchingUserFunction(LispPtr& aParameters,
                                             bool aVariables) :
    iParameters(),
    iRules(),
    iParamList(aParameters),
    iVariables(aVariables)
{
    for (LispIterator iter(aParameters); iter.getObj(); ++iter) {
        if (!iter.getObj()->String())
            throw LispErrCreatingUserFunction();

        BranchParameter param(iter.getObj()->String());
        iParameters.push_back(param);
    }
}

BranchingUserFunction::~BranchingUserFunction()
{
    for (BranchRuleBase* p : iRules)
        delete p;
}

namespace {

    // The symbol, or the symbols in the list, which aVariables is
    std::vector<const LispString*> Symbols(LispEnvironment& aEnvironment,
                                           const LispPtr& aVariables)
    {
        std::vector<const LispString*> symbols;
        const auto add = [&symbols](LispObject* p) {
            if (auto* atom = dynamic_cast<LispAtom*>(p))
                symbols.push_back(atom->String());
        };

        if (InternalIsList(aEnvironment, aVariables)) {
            const LispPtr& first = (*aVariables->SubList())->Nixed();
            for (LispObject* p = first; p; p = p->Nixed())
                add(p);
        } else {
            add(aVariables);
        }

        return symbols;
    }

    // Whether one of the symbols occurs in aExpression. Not recursive, as
    // expressions can be nested deeply
    bool Occurs(const std::vector<const LispString*>& aSymbols,
                LispObject* aExpression)
    {
        std::vector<LispObject*> pending{aExpression};
        while (!pending.empty()) {
            LispObject* object = pending.back();
            pending.pop_back();

            if (LispPtr* list = object->SubList()) {
                for (LispObject* p = *list; p; p = p->Nixed())
                    pending.push_back(p);
            } else if (auto* atom = dynamic_cast<LispAtom*>(object)) {
                if (std::find(aSymbols.begin(),
                              aSymbols.end(),
                              atom->String()) != aSymbols.end())
                    return true;
            }
        }
        return false;
    }

    // The elements of the list aFacts which aren't about aVariables
    LispPtr FactsWithout(LispEnvironment& aEnvironment,
                         const LispPtr& aFacts,
                         const LispPtr& aVariables)
    {
        const std::vector<const LispString*> symbols =
            Symbols(aEnvironment, aVariables);

        LispPtr result(aEnvironment.iList->Copy());
        LispObject* last = result;
        const LispPtr& first = (*aFacts->SubList())->Nixed();
        for (LispObject* p = first; p; p = p->Nixed()) {
            if (Occurs(symbols, p))
                continue;
            last->Nixed() = p->Copy();
            last = last->Nixed();
        }
        return LispPtr(LispSubList::New(result));
    }
}

LispPtr BranchingUserFunction::EvaluateBound(LispEnvironment& aEnvironment,
                                             LispPtr& aArguments,
                                             LispPtr* aValues) const
{
    LispPtr facts(aEnvironment.Facts());

    LispIterator iter(aArguments);
    ++iter;
    for (std::size_t i = 0; i < iParameters.size() && iter.getObj();
         ++i, ++iter) {
        if (!iParameters[i].iBound)
            continue;

        if (iParameters[i].iHold)
            aValues[i] = iter.getObj()->Copy();
        else
            InternalEval(aEnvironment, aValues[i], *iter);

        if (facts)
            facts = FactsWithout(aEnvironment, facts, aValues[i]);
    }

    return facts;
}

void BranchingUserFunction::Evaluate(LispPtr& aResult,
                                     LispEnvironment& aEnvironment,
                                     LispPtr& aArguments) const
{
    const unsigned arity = Arity();

    if (Traced()) {
        LispPtr tr(LispSubList::New(aArguments));
        TraceShowEnter(aEnvironment, tr);
        tr = nullptr;
    }

    LispIterator iter(aArguments);
    ++iter;

    // unrollable arguments
    std::unique_ptr<LispPtr[]> arguments(arity == 0 ? nullptr
                                                    : new LispPtr[arity]);

    // The bound variables come first, because the other arguments are evaluated
    // without what is known about the free variables of the same names
    std::optional<LispLocalFacts> facts;
    if (iBinds && aEnvironment.Facts())
        facts.emplace(aEnvironment,
                      EvaluateBound(aEnvironment, aArguments, arguments.get()));

    // Walk over all arguments, evaluating them as necessary
    for (unsigned i = 0; i < arity; ++i, ++iter) {
        if (!iter.getObj())
            throw LispErrWrongNumberOfArgs();

        if (arguments[i])
            continue;

        if (iParameters[i].iHold) {
            arguments[i] = iter.getObj()->Copy();
        } else {
            // Check(iter.getObj(), KLispErrWrongNumberOfArgs);  // checked
            // above
            InternalEval(aEnvironment, arguments[i], *iter);
        }
    }

    if (Traced()) {
        LispIterator iter(aArguments);
        for (unsigned i = 0; i < arity; ++i)
            TraceShowArg(aEnvironment, *++iter, arguments[i]);
    }

    // declare a new local stack.
    LispLocalFrame frame(aEnvironment, Fenced());

    // define the local variables.
    if (iVariables) {
        for (unsigned i = 0; i < arity; ++i) {
            const LispString* variable = iParameters[i].iParameter;
            // set the variable to the new value
            aEnvironment.NewLocal(variable, arguments[i]);
        }
    }

    // walk the rules database, returning the evaluated result if the
    // predicate is true.
    UserStackInformation& st = aEnvironment.iEvaluator->StackInformation();
    for (std::size_t i = 0; i < iRules.size();) {
        BranchRuleBase* thisRule = iRules[i];
        assert(thisRule);

        st.iRulePrecedence = thisRule->Precedence();
        bool matches = thisRule->Matches(aEnvironment, arguments.get());
        if (matches) {
            st.iSide = 1;
            InternalEval(aEnvironment, aResult, thisRule->Body());
            goto FINISH;
        }

        i = NextRule(i, thisRule);
    }

    // No predicate was true: return a new expression with the evaluated
    // arguments.

    {
        LispPtr full(aArguments->Copy());
        if (arity == 0) {
            full->Nixed() = nullptr;
        } else {
            full->Nixed() = arguments[0];
            for (unsigned i = 0; i < arity - 1; ++i)
                arguments[i]->Nixed() = arguments[i + 1];
        }
        aResult = LispSubList::New(full);
    }

FINISH:
    if (Traced()) {
        LispPtr tr(LispSubList::New(aArguments));
        TraceShowLeave(aEnvironment, aResult, tr);
        tr = nullptr;
    }
}

std::size_t BranchingUserFunction::NextRule(std::size_t aIndex,
                                            const BranchRuleBase* aRule) const
{
    // Trying a rule can load a file which adds rules to this function. If the
    // rule isn't in its place any more, some were added before it, and they
    // have to be tried first.
    if (aIndex < iRules.size() && iRules[aIndex] == aRule)
        return aIndex + 1;

    return 0;
}

bool BranchingUserFunction::HoldsArgument(std::size_t aIndex) const
{
    if (iParameters.empty())
        return false;

    return iParameters[std::min(aIndex, iParameters.size() - 1)].iHold;
}

void BranchingUserFunction::HoldArgument(const LispString* aVariable)
{
    const std::size_t nrc = iParameters.size();
    for (std::size_t i = 0; i < nrc; ++i) {
        if (iParameters[i].iParameter == aVariable)
            iParameters[i].iHold = true;
    }
}

void BranchingUserFunction::BindArgument(const LispString* aVariable)
{
    for (BranchParameter& parameter : iParameters) {
        if (parameter.iParameter == aVariable) {
            parameter.iBound = true;
            iBinds = true;
        }
    }
}

unsigned BranchingUserFunction::Arity() const
{
    return iParameters.size();
}

bool BranchingUserFunction::IsArity(unsigned aArity) const
{
    return Arity() == aArity;
}

void BranchingUserFunction::DeclareRule(int aPrecedence,
                                        LispPtr& aPredicate,
                                        LispPtr& aBody)
{
    // New branching rule.
    BranchRule* newRule = new BranchRule(aPrecedence, aPredicate, aBody);

    if (!newRule)
        throw LispErrCreatingRule();

    InsertRule(aPrecedence, newRule);
}

void BranchingUserFunction::DeclareRule(int aPrecedence, LispPtr& aBody)
{
    // New branching rule.
    BranchRule* newRule = new BranchRuleTruePredicate(aPrecedence, aBody);

    if (!newRule)
        throw LispErrCreatingRule();

    InsertRule(aPrecedence, newRule);
}

void BranchingUserFunction::DeclarePattern(int aPrecedence,
                                           LispPtr& aPredicate,
                                           LispPtr& aBody)
{
    // New branching rule.
    BranchPattern* newRule = new BranchPattern(aPrecedence, aPredicate, aBody);

    if (!newRule)
        throw LispErrCreatingRule();

    InsertRule(aPrecedence, newRule);
}

void BranchingUserFunction::InsertRule(int aPrecedence, BranchRuleBase* newRule)
{
    // Find place to insert
    int low, high, mid;
    low = 0;
    high = iRules.size();

    // Constant time: find out if the precedence is before any of the
    // currently defined rules or past them.
    if (high > 0) {
        if (iRules[0]->Precedence() > aPrecedence) {
            mid = 0;
            goto CONTINUE;
        }
        if (iRules[high - 1]->Precedence() < aPrecedence) {
            mid = high;
            goto CONTINUE;
        }
    }

    // Otherwise, O(log n) search algorithm for place to insert
    for (;;) {
        if (low >= high) {
            mid = low;
            goto CONTINUE;
        }
        mid = (low + high) >> 1;

        if (iRules[mid]->Precedence() > aPrecedence) {
            high = mid;
        } else if (iRules[mid]->Precedence() < aPrecedence) {
            low = (++mid);
        } else {
            goto CONTINUE;
        }
    }
CONTINUE:
    // Insert it
    iRules.insert(iRules.begin() + mid, newRule);
}

const LispPtr& BranchingUserFunction::ArgList() const
{
    return iParamList;
}

ListedBranchingUserFunction::ListedBranchingUserFunction(LispPtr& aParameters) :
    BranchingUserFunction(aParameters)
{
}

bool ListedBranchingUserFunction::IsArity(unsigned aArity) const
{
    // nr arguments handled is bound by a minimum: the number of arguments
    // to this function.
    return Arity() <= aArity;
}

void ListedBranchingUserFunction::Evaluate(LispPtr& aResult,
                                           LispEnvironment& aEnvironment,
                                           LispPtr& aArguments) const
{
    LispPtr newArgs;
    LispIterator iter(aArguments);
    LispPtr* ptr = &newArgs;
    const int arity = Arity();
    // Make a copy of the arguments first
    // TODO: if we were to change the internal representation to a cons cell,
    // this copying would not be needed
    for (int i = 0; i < arity && iter.getObj(); ++i, ++iter) {
        *ptr = iter.getObj()->Copy();
        ptr = &((*ptr)->Nixed());
    }

    if (!iter.getObj()->Nixed()) {
        (*ptr) = (iter.getObj()->Copy());
        ++iter;
        assert(!iter.getObj());
    } else {
        LispPtr head(aEnvironment.iList->Copy());
        head->Nixed() = iter.getObj();
        *ptr = (LispSubList::New(head));
    }
    BranchingUserFunction::Evaluate(aResult, aEnvironment, newArgs);
}

MacroUserFunction::MacroUserFunction(LispPtr& aParameters) :
    BranchingUserFunction(aParameters)
{
    LispIterator iter(aParameters);
    for (int i = 0; iter.getObj(); i++, ++iter) {
        if (!iter.getObj()->String())
            throw LispErrCreatingUserFunction();

        iParameters[i].iHold = true;
    }
    UnFence();
}

void MacroUserFunction::BindArgument(const LispString*)
{
    throw LispErrInvalidArg();
}

void MacroUserFunction::Evaluate(LispPtr& aResult,
                                 LispEnvironment& aEnvironment,
                                 LispPtr& aArguments) const
{
    if (Traced()) {
        LispPtr tr(LispSubList::New(aArguments));
        TraceShowEnter(aEnvironment, tr);
        tr = (nullptr);
    }

    {
        TemplateExpander expander(aEnvironment, TemplateExpander::Macro);
        LispPtr expansion;
        // not the one of ListedMacroUserFunction, whose Evaluate has already
        // put the arguments into a list
        if (MacroUserFunction::Expand(
                expansion, aEnvironment, aArguments, expander))
            InternalEval(aEnvironment, aResult, expansion);
        else
            aResult = expansion;
    }

    if (Traced()) {
        LispPtr tr(LispSubList::New(aArguments));
        TraceShowLeave(aEnvironment, aResult, tr);
        tr = nullptr;
    }
}

bool MacroUserFunction::Expand(LispPtr& aResult,
                               LispEnvironment& aEnvironment,
                               LispPtr& aArguments,
                               TemplateExpander& aExpander) const
{
    const unsigned arity = Arity();

    LispIterator iter(aArguments);
    ++iter;

    // unrollable arguments
    std::unique_ptr<LispPtr[]> arguments(arity == 0 ? nullptr
                                                    : new LispPtr[arity]);

    // Walk over all arguments, evaluating them as necessary
    for (unsigned i = 0; i < arity; ++i, ++iter) {
        if (!iter.getObj())
            throw LispErrWrongNumberOfArgs();

        if (iParameters[i].iHold)
            arguments[i] = iter.getObj()->Copy();
        else
            InternalEval(aEnvironment, arguments[i], *iter);
    }

    if (Traced()) {
        LispIterator iter(aArguments);
        // TODO: ideally we would only need an iterator here
        ++iter;
        for (unsigned i = 0; i < arity; ++i) {
            TraceShowArg(aEnvironment, *iter, arguments[i]);
            ++iter;
        }
    }

    {
        // declare a new local stack.
        LispLocalFrame frame(aEnvironment, false);

        // define the local variables.
        for (unsigned i = 0; i < arity; ++i) {
            const LispString* variable = iParameters[i].iParameter;
            // set the variable to the new value
            aEnvironment.NewLocal(variable, arguments[i]);
        }

        // walk the rules database, returning the expanded body if the
        // predicate is true.
        UserStackInformation& st = aEnvironment.iEvaluator->StackInformation();
        for (std::size_t i = 0; i < iRules.size();) {
            BranchRuleBase* thisRule = iRules[i];
            assert(thisRule);

            st.iRulePrecedence = thisRule->Precedence();
            const bool matches =
                thisRule->Matches(aEnvironment, arguments.get());
            if (matches) {
                st.iSide = 1;

                aExpander.Expand(aResult, thisRule->Body());
                return true;
            }

            i = NextRule(i, thisRule);
        }
    }

    // No predicate was true: return a new expression with the evaluated
    // arguments.
    LispPtr full(aArguments->Copy());
    if (arity == 0) {
        full->Nixed() = nullptr;
    } else {
        full->Nixed() = arguments[0];
        for (unsigned i = 0; i + 1 < arity; ++i) {
            arguments[i]->Nixed() = arguments[i + 1];
        }
    }
    aResult = LispSubList::New(full);
    return false;
}

ListedMacroUserFunction::ListedMacroUserFunction(LispPtr& aParameters) :
    MacroUserFunction(aParameters)
{
}

bool ListedMacroUserFunction::IsArity(unsigned aArity) const
{
    return Arity() <= aArity;
}

void ListedMacroUserFunction::Evaluate(LispPtr& aResult,
                                       LispEnvironment& aEnvironment,
                                       LispPtr& aArguments) const
{
    LispPtr newArgs;
    ListArguments(newArgs, aEnvironment, aArguments);
    MacroUserFunction::Evaluate(aResult, aEnvironment, newArgs);
}

bool ListedMacroUserFunction::Expand(LispPtr& aResult,
                                     LispEnvironment& aEnvironment,
                                     LispPtr& aArguments,
                                     TemplateExpander& aExpander) const
{
    LispPtr newArgs;
    ListArguments(newArgs, aEnvironment, aArguments);
    return MacroUserFunction::Expand(
        aResult, aEnvironment, newArgs, aExpander);
}

void ListedMacroUserFunction::ListArguments(LispPtr& aResult,
                                            LispEnvironment& aEnvironment,
                                            LispPtr& aArguments) const
{
    LispIterator iter(aArguments);
    LispPtr* ptr = &aResult;
    const int arity = Arity();
    // TODO: the code would look a lot easier if we could do with only an
    // iterator
    for (int i = 0; i < arity && iter.getObj(); ++i, ++iter) {
        *ptr = (*iter)->Copy();
        ptr = &((*ptr)->Nixed());
    }

    if (!iter.getObj()->Nixed()) {
        *ptr = iter.getObj()->Copy();
        (*ptr)->Nixed();
        ++iter;
        assert(!iter.getObj());
    } else {
        LispPtr head(aEnvironment.iList->Copy());
        head->Nixed() = iter.getObj();
        *ptr = LispSubList::New(head);
    }
}
