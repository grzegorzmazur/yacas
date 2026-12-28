#include "yacas/substitute.h"
#include "yacas/lispatom.h"
#include "yacas/lispeval.h"
#include "yacas/stackguard.h"
#include "yacas/standard.h"

#include <algorithm>
#include <string>

// Subst, Substitute, FullSubstitute
void InternalSubstitute(LispPtr& aTarget,
                        LispPtr& aSource,
                        SubstBehaviourBase& aBehaviour)
{
    LispObject* object = aSource;
    assert(object);
    if (!aBehaviour.Matches(aTarget, aSource)) {
        LispPtr* oldList = object->SubList();
        if (oldList) {
            CheckStack();

            LispPtr newList;
            LispPtr* next = &newList;
            while (!!(*oldList)) {
                InternalSubstitute(*next, *oldList, aBehaviour);
                oldList = &(*oldList)->Nixed();
                next = &(*next)->Nixed();
            }

            aTarget = (LispSubList::New(newList));
        } else {
            aTarget = (object->Copy());
        }
    }
}

SubstBehaviour::SubstBehaviour(LispEnvironment& aEnvironment,
                               LispPtr& aToMatch,
                               LispPtr& aToReplaceWith) :
    iEnvironment(aEnvironment),
    iToMatch(aToMatch),
    iToReplaceWith(aToReplaceWith)
{
}

bool SubstBehaviour::Matches(LispPtr& aResult, LispPtr& aElement)
{
    if (InternalEquals(iEnvironment, aElement, iToMatch)) {
        aResult = iToReplaceWith->Copy();
        return true;
    }
    return false;
}

LocalSymbolBehaviour::LocalSymbolBehaviour(
    LispEnvironment& aEnvironment,
    const std::vector<const LispString*>&& aOriginalNames,
    const std::vector<const LispString*>&& aNewNames) :
    iEnvironment(aEnvironment),
    iOriginalNames(aOriginalNames),
    iNewNames(aNewNames)
{
}

bool LocalSymbolBehaviour::Matches(LispPtr& aResult, LispPtr& aElement)
{
    const LispString* name = aElement->String();
    if (!name)
        return false;

    const std::size_t iNrNames = iOriginalNames.size();
    for (std::size_t i = 0; i < iNrNames; ++i)
        if (name == iOriginalNames[i]) {
            aResult = LispAtom::New(iEnvironment, *iNewNames[i]);
            return true;
        }
    return false;
}

TemplateExpander::TemplateExpander(LispEnvironment& aEnvironment, Kind aKind) :
    iEnvironment(aEnvironment),
    iKind(aKind),
    iRenamed(false)
{
}

TemplateExpander::~TemplateExpander()
{
    if (iRenamed)
        --iEnvironment.iExpansionDepth;
}

void TemplateExpander::Expand(LispPtr& aResult, LispPtr& aTemplate)
{
    FindLocals(aTemplate);
    RenameLocals();
    ExpandTerm(aResult, aTemplate, false);
}

// Collect the names in the calls of Local(). In Local(@a), the variable is the
// caller's choice.
void TemplateExpander::FindLocals(LispPtr& aTerm)
{
    LispPtr* subList = aTerm->SubList();
    if (!subList || !*subList)
        return;

    CheckStack();

    LispPtr& head = *subList;
    const LispString* op = head->String();
    const bool isLocal = op && *op == "Local";

    for (LispPtr* p = isLocal ? &head->Nixed() : &head; !!*p;
         p = &(*p)->Nixed()) {
        const LispString* name = isLocal ? (*p)->String() : nullptr;
        if (!name)
            FindLocals(*p);
        else if (std::none_of(iLocals.begin(),
                              iLocals.end(),
                              [name](const Renaming& l) {
                                  return l.first == name;
                              }))
            iLocals.emplace_back(name, LispPtr());
    }
}

// The number of expansions being evaluated is enough to tell the variables of
// all of them apart, also when a macro calls itself. Unlike with a counter,
// the symbol table doesn't grow with each expansion.
void TemplateExpander::RenameLocals()
{
    if (iLocals.empty())
        return;

    const std::string suffix =
        "'" + std::to_string(iEnvironment.iExpansionDepth++);
    iRenamed = true;

    for (auto& l : iLocals)
        l.second = LispAtom::New(iEnvironment, "$" + *l.first + suffix);
}

bool TemplateExpander::IsParameter(const LispString* aName) const
{
    return iKind == Macro && aName && iEnvironment.IsInCurrentFrame(aName);
}

// Whether this is the head of @a. With two arguments, it is the infix operator,
// which applies a function.
static bool IsUnquote(const LispPtr& aHead)
{
    const LispString* op = aHead->String();
    return op && *op == "@" && !!aHead->Nixed() && !aHead->Nixed()->Nixed();
}

const LispPtr* TemplateExpander::NewName(const LispString* aName) const
{
    for (const auto& l : iLocals)
        if (l.first == aName)
            return &l.second;
    return nullptr;
}

void TemplateExpander::ExpandTerm(LispPtr& aResult, LispPtr& aTerm, bool aNested)
{
    if (const LispString* name = aTerm->String()) {
        const LispPtr* newName = NewName(name);
        aResult = newName ? (*newName)->Copy() : aTerm->Copy();
        return;
    }

    LispPtr* subList = aTerm->SubList();
    if (!subList || !*subList) {
        aResult = aTerm->Copy();
        return;
    }

    CheckStack();

    LispPtr& head = *subList;
    LispPtr newHead;

    if (const LispString* op = head->String()) {
        if (IsUnquote(head) && Unquote(aResult, head->Nixed(), aNested))
            return;
        if (*op == "`")
            aNested = true;
        // not renamed: a function can have the same name as a variable
        newHead = head->Copy();
    } else {
        ExpandTerm(newHead, head, aNested);
    }

    ExpandArguments(aResult, newHead, head->Nixed(), aNested);
}

void TemplateExpander::ExpandArguments(LispPtr& aResult,
                                       LispPtr& aHead,
                                       LispPtr& aArguments,
                                       bool aNested)
{
    LispPtr* next = &aHead->Nixed();
    *next = nullptr;
    for (LispPtr* p = &aArguments; !!*p; p = &(*p)->Nixed()) {
        ExpandTerm(*next, *p, aNested);
        next = &(*next)->Nixed();
    }
    aResult = LispSubList::New(aHead);
}

// Replace @a or @f(x), given a or f(x). Returns false if it isn't for this
// expansion.
bool TemplateExpander::Unquote(LispPtr& aResult, LispPtr& aTerm, bool aNested)
{
    LispPtr* call = aTerm->SubList();
    if (call && !*call)
        call = nullptr;

    LispPtr& name = call ? *call : aTerm;

    if (aNested && !IsParameter(name->String())) {
        const LispPtr* newName = call ? NewName(name->String()) : nullptr;
        if (!newName)
            return false;

        // left for the nested backquote, but in @f(x), unlike in f(x), f is a
        // variable of the template
        LispPtr function((*newName)->Copy());
        LispPtr unquote(LispAtom::New(iEnvironment, "@"));
        ExpandArguments(unquote->Nixed(), function, name->Nixed(), aNested);
        aResult = LispSubList::New(unquote);
        return true;
    }

    if (!call) {
        iEnvironment.iEvaluator->Eval(iEnvironment, aResult, name);
        return true;
    }

    // @(@x) leaves @x for a macro or backquote in the expansion
    if (name->String() && !IsUnquote(name))
        CheckHasValue(*name->String());

    LispPtr function;
    iEnvironment.iEvaluator->Eval(iEnvironment, function, name);
    ExpandArguments(aResult, function, name->Nixed(), aNested);
    return true;
}

// Without a value there is nothing to replace. This is a mistake like @(a+b),
// @Sin(x), or @n!, which is read as @(n!).
void TemplateExpander::CheckHasValue(const LispString& aFunction) const
{
    LispPtr value;
    iEnvironment.GetVariable(&aFunction, value);
    if (!value)
        throw LispErrGeneric("In @f(x), f is replaced by its value, but " +
                             aFunction +
                             " has no value.\nTo use the value of a variable "
                             "in an expression, write (@x).");
}
