#ifndef YACAS_EVALFUNCBASE_H
#define YACAS_EVALFUNCBASE_H

#include <cstddef>

// class EvalFuncBase defines the interface to 'something that can
// evaluate'
class LispEnvironment;
class EvalFuncBase
{
public:
    virtual void Evaluate(LispPtr& aResult,LispEnvironment& aEnvironment,
                  LispPtr& aArguments) const = 0;

    /// Whether the argument with the given index, counted from 0, is passed
    /// on without being evaluated.
    virtual bool HoldsArgument(std::size_t aIndex) const = 0;

    virtual ~EvalFuncBase() = default;
};

#endif
