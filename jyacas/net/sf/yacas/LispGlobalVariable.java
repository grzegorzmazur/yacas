package net.sf.yacas;


/// Value of a Lisp global variable.
/// A lazy variable is evaluated when it is used: once in exact mode, and each
/// time in numeric mode or while there are facts, where the result isn't kept.
/// \sa LispEnvironment::GetVariable()

final class LispGlobalVariable
{
  public LispGlobalVariable(LispPtr aValue)
  {
    iValue.Set(aValue.Get());
  }
  LispPtr iValue = new LispPtr();
  boolean iLazy = false;
  boolean iEvaluated = false;  // iValue is the result of the exact evaluation
}
