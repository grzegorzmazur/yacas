#ifndef YACAS_DELAYEDCLASS_H
#define YACAS_DELAYEDCLASS_H

#include "genericobject.h"
#include "lispobject.h"
#include "lispstring.h"

#include <utility>
#include <vector>

class LispEnvironment;

/// An expression which is evaluated when its value is needed, and only once.
///
/// It keeps the values of the local variables which occur in the expression,
/// and it is evaluated at the precision, in the numeric mode and with the facts
/// with which it was created, so that the value doesn't depend on where it is
/// needed.
class DelayedClass final: public GenericClass
{
public:
    DelayedClass(LispEnvironment& aEnvironment, const LispPtr& aExpression);
    const char* TypeName() const override;

    /// Set \a aResult to the value of \a aObject if this is a delayed
    /// expression, and to \a aObject otherwise.
    static void Force(LispEnvironment& aEnvironment,
                      LispPtr& aResult,
                      const LispPtr& aObject);

private:
    enum class State { Pending, Evaluating, Evaluated };

    static DelayedClass* Delayed(const LispPtr& aObject);

    void KeepLocals(LispEnvironment& aEnvironment);
    void Evaluate(LispEnvironment& aEnvironment, LispPtr& aResult);
    void SetValue(const LispPtr& aValue);

    State iState = State::Pending;
    LispPtr iExpression;
    LispPtr iValue;

    /// Local variables which occur in the expression. The value is null for a
    /// variable which had none.
    std::vector<std::pair<LispStringSmartPtr, LispPtr>> iLocals;
    const int iPrecision;
    const bool iNumericMode;
    LispPtr iFacts;
    const bool iSecure;
};

inline
const char* DelayedClass::TypeName() const
{
    return "\"Delayed\"";
}

#endif
