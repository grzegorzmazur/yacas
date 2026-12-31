package net.sf.yacas;



// class EvalFuncBase defines the interface to 'something that can
// evaluate'
abstract class EvalFuncBase
{
  public abstract void Evaluate(LispPtr aResult,LispEnvironment aEnvironment, LispPtr aArguments) throws Exception;

  /// Whether the argument with the given index, counted from 0, is passed on
  /// without being evaluated.
  public abstract boolean HoldsArgument(int aIndex);
}
