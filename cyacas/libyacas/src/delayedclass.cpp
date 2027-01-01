#include "yacas/delayedclass.h"

#include "yacas/errors.h"
#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"
#include "yacas/lispeval.h"
#include "yacas/noncopyable.h"

#include <algorithm>
#include <optional>

DelayedClass::DelayedClass(LispEnvironment& aEnvironment,
                           const LispPtr& aExpression) :
    iExpression(aExpression),
    iPrecision(aEnvironment.Precision()),
    iNumericMode(aEnvironment.NumericMode()),
    iFacts(aEnvironment.Facts()),
    iSecure(aEnvironment.secure)
{
    KeepLocals(aEnvironment);
}

DelayedClass* DelayedClass::Delayed(const LispPtr& aObject)
{
    return dynamic_cast<DelayedClass*>(aObject->Generic());
}

void DelayedClass::KeepLocals(LispEnvironment& aEnvironment)
{
    // not recursive, as expressions can be nested deeply
    std::vector<LispObject*> pending{iExpression};

    while (!pending.empty()) {
        LispObject* object = pending.back();
        pending.pop_back();

        if (LispPtr* list = object->SubList()) {
            for (LispObject* p = *list; p; p = p->Nixed())
                pending.push_back(p);
            continue;
        }

        // neither a number nor a generic object
        LispAtom* atom = dynamic_cast<LispAtom*>(object);
        if (!atom)
            continue;

        const LispString* name = atom->String();
        if (std::any_of(
                iLocals.begin(), iLocals.end(), [name](const auto& local) {
                    return local.first == name;
                }))
            continue;

        LispPtr value;
        if (aEnvironment.GetLocal(name, value))
            iLocals.emplace_back(name, value);
    }
}

void DelayedClass::Evaluate(LispEnvironment& aEnvironment, LispPtr& aResult)
{
    iState = State::Evaluating;

    const LispLocalPrecision precision(aEnvironment, iPrecision);
    const LispLocalNumericMode mode(aEnvironment, iNumericMode);
    const LispLocalFacts facts(aEnvironment, iFacts);
    std::optional<LispSecureFrame> secure;
    if (iSecure)
        secure.emplace(aEnvironment);

    const LispLocalFrame frame(aEnvironment, true);
    for (const auto& local : iLocals)
        aEnvironment.NewLocal(local.first, local.second);

    aEnvironment.iEvaluator->Eval(aEnvironment, aResult, iExpression);
}

void DelayedClass::SetValue(const LispPtr& aValue)
{
    iValue = aValue;
    iState = State::Evaluated;
    iExpression = nullptr;
    iFacts = nullptr;
    iLocals.clear();
}

void DelayedClass::Force(LispEnvironment& aEnvironment,
                         LispPtr& aResult,
                         const LispPtr& aObject)
{
    // The value can be a delayed expression again. These are followed in a loop
    // and all get the final value, so there can be any number of them.
    struct Chain: NonCopyable {
        std::vector<LispPtr> objects;

        ~Chain()
        {
            // there was an error, so that they have to be evaluated again
            for (const LispPtr& object : objects)
                if (DelayedClass* d = Delayed(object);
                    d->iState == State::Evaluating)
                    d->iState = State::Pending;
        }
    } chain;

    LispPtr current(aObject);
    while (DelayedClass* delayed = Delayed(current)) {
        if (delayed->iState == State::Evaluated) {
            current = delayed->iValue;
            break;
        }

        if (delayed->iState == State::Evaluating)
            throw LispErrGeneric("A delayed expression needs its own value");

        // nobody needs the value of an object which is used only here
        if (current->use_count() > 1 || delayed->iReferenceCount > 1)
            chain.objects.push_back(current);

        LispPtr value;
        delayed->Evaluate(aEnvironment, value);
        current = value;
    }

    for (const LispPtr& object : chain.objects)
        Delayed(object)->SetValue(current);

    aResult = current->Copy();
}
