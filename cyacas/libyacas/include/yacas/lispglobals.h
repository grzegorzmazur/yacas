
/** \file lispglobals.h
 *  Storage of globals in a associated hash
 *
 */

#ifndef YACAS_LISPGLOBALS_H
#define YACAS_LISPGLOBALS_H

#include "lispobject.h"
#include "lisphash.h"


/// Value of a Lisp global variable.
/// If the variable is lazy, the value in #iValue may have to be
/// evaluated to get the value of the Lisp variable.
/// \sa LispEnvironment::GetVariable()

class LispGlobalVariable {
public:
    explicit LispGlobalVariable(const LispPtr& aValue): iValue(aValue) {}

    LispPtr iValue;
    // The variable is evaluated when it is used: once in exact mode, and each
    // time in numeric mode or while there are facts, where the result isn't
    // kept.
    bool iLazy = false;
    bool iEvaluated = false; // iValue is the result of the exact evaluation
};

typedef std::unordered_map<LispStringSmartPtr, LispGlobalVariable, std::hash<const LispString*> > LispGlobal;

#endif

