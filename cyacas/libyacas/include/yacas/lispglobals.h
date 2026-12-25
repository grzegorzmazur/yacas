
/** \file lispglobals.h
 *  Storage of globals in a associated hash
 *
 */

#ifndef YACAS_LISPGLOBALS_H
#define YACAS_LISPGLOBALS_H

#include "lispobject.h"
#include "lisphash.h"


/// Value of a Lisp global variable.
/// The only special feature of this class is the attribute
/// #iEvalBeforeReturn, which defaults to #false. If this
/// attribute is set to #true, the value in #iValue needs to be
/// evaluated to get the value of the Lisp variable.
/// \sa LispEnvironment::GetVariable()

class LispGlobalVariable {
public:
    LispGlobalVariable(LispPtr& aValue): iValue(aValue), iEvalBeforeReturn(false) {}

    void SetEvalBeforeReturn(bool aEval);

    LispPtr iValue;
    bool iEvalBeforeReturn;
};

typedef std::unordered_map<LispStringSmartPtr, LispGlobalVariable, std::hash<const LispString*> > LispGlobal;


inline
void LispGlobalVariable::SetEvalBeforeReturn(bool aEval)
{
    iEvalBeforeReturn = aEval;
}

#endif

