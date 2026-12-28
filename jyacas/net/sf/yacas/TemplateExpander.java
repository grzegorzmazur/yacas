package net.sf.yacas;

import java.util.HashMap;
import java.util.Map;

/** Expands a template, which is the argument of a backquote or the body of a
 * macro, as in LISP.
 *
 * 1) @a is replaced with the value of a.
 * 2) @f(x) is replaced with g(x) if the value of f is g.
 * 3) Variables which the template itself declares with Local() are renamed, so
 *    that they can't hide variables of the same name in the expressions that
 *    replace @a.
 * 4) In a backquote inside the template, only the parameters of the macro are
 *    replaced. The rest is left for when that backquote is evaluated.
 *
 * The new names are only unique until the expander is closed, so it has to be
 * kept open until the expression has been evaluated.
 */
final class TemplateExpander implements AutoCloseable
{
  enum Kind { BACKQUOTE, MACRO }

  TemplateExpander(LispEnvironment aEnvironment, Kind aKind)
  {
    iEnvironment = aEnvironment;
    iKind = aKind;
  }

  @Override
  public void close()
  {
    if (iRenamed)
      iEnvironment.iExpansionDepth--;
    iRenamed = false;
  }

  /// Expand a template. For a macro, the local frame with its parameters has
  /// to be the current one. To be called once.
  void Expand(LispPtr aResult, LispPtr aTemplate) throws Exception
  {
    FindLocals(aTemplate.Get());
    RenameLocals();
    ExpandTerm(aResult, aTemplate.Get(), false);
  }

  // Collect the names in the calls of Local(). In Local(@a), the variable is
  // the caller's choice.
  private void FindLocals(LispObject aTerm) throws Exception
  {
    LispPtr subList = aTerm.SubList();
    if (subList == null || subList.Get() == null)
      return;

    LispObject term = subList.Get();
    boolean isLocal = "Local".equals(term.String());
    if (isLocal)
      term = term.Next().Get();

    for (; term != null; term = term.Next().Get())
    {
      String name = isLocal ? term.String() : null;
      if (name == null)
        FindLocals(term);
      else
        iLocals.put(name, name);
    }
  }

  // The number of expansions being evaluated is enough to tell the variables
  // of all of them apart, also when a macro calls itself.
  private void RenameLocals()
  {
    if (iLocals.isEmpty())
      return;

    String suffix = "'" + iEnvironment.iExpansionDepth;
    iEnvironment.iExpansionDepth++;
    iRenamed = true;

    iLocals.replaceAll((name, unused) -> "$" + name + suffix);
  }

  private boolean IsParameter(String aName)
  {
    return iKind == Kind.MACRO && aName != null && iEnvironment.IsInCurrentFrame(aName);
  }

  // Whether this is the head of @a. With two arguments, it is the infix
  // operator, which applies a function.
  private static boolean IsUnquote(LispObject aHead) throws Exception
  {
    LispObject argument = aHead.Next().Get();
    return "@".equals(aHead.String()) && argument != null && argument.Next().Get() == null;
  }

  private void ExpandTerm(LispPtr aResult, LispObject aTerm, boolean aNested) throws Exception
  {
    LispPtr subList = aTerm.SubList();
    if (subList == null || subList.Get() == null)
    {
      String newName = iLocals.isEmpty() ? null : iLocals.get(aTerm.String());
      if (newName != null)
        aResult.Set(LispAtom.New(iEnvironment, newName));
      else
        aResult.Set(aTerm.Copy(false));
      return;
    }

    LispObject head = subList.Get();
    LispPtr newHead = new LispPtr();
    boolean nested = aNested;

    String op = head.String();
    if (op != null)
    {
      if (IsUnquote(head) && Unquote(aResult, head.Next().Get(), nested))
        return;
      if (op.equals("`"))
        nested = true;
      // not renamed: a function can have the same name as a variable
      newHead.Set(head.Copy(false));
    }
    else
    {
      ExpandTerm(newHead, head, nested);
    }

    ExpandArguments(aResult, newHead.Get(), head.Next().Get(), nested);
  }

  private void ExpandArguments(LispPtr aResult, LispObject aHead, LispObject aArguments,
                               boolean aNested) throws Exception
  {
    LispPtr next = aHead.Next();
    next.Set(null);
    for (LispObject arg = aArguments; arg != null; arg = arg.Next().Get())
    {
      ExpandTerm(next, arg, aNested);
      next = next.Get().Next();
    }
    aResult.Set(LispSubList.New(aHead));
  }

  // Replace @a or @f(x), given a or f(x). Returns false if it isn't for this
  // expansion.
  private boolean Unquote(LispPtr aResult, LispObject aTerm, boolean aNested) throws Exception
  {
    LispPtr subList = aTerm.SubList();
    boolean isCall = subList != null && subList.Get() != null;
    LispObject name = isCall ? subList.Get() : aTerm;

    if (aNested && !IsParameter(name.String()))
    {
      String newName = isCall ? iLocals.get(name.String()) : null;
      if (newName == null)
        return false;

      // left for the nested backquote, but in @f(x), unlike in f(x), f is a
      // variable of the template
      LispObject unquote = LispAtom.New(iEnvironment, "@");
      ExpandArguments(unquote.Next(), LispAtom.New(iEnvironment, newName), name.Next().Get(), aNested);
      aResult.Set(LispSubList.New(unquote));
      return true;
    }

    // @(@x) leaves @x for a macro or backquote in the expansion
    if (isCall && name.String() != null && !IsUnquote(name))
      CheckHasValue(name.String());

    LispPtr value = new LispPtr();
    iEnvironment.iEvaluator.Eval(iEnvironment, value, new LispPtr(name));

    if (isCall)
      ExpandArguments(aResult, value.Get(), name.Next().Get(), aNested);
    else
      aResult.Set(value.Get());
    return true;
  }

  // Without a value there is nothing to replace. This is a mistake like @(a+b),
  // @Sin(x), or @n!, which is read as @(n!).
  private void CheckHasValue(String aFunction) throws Exception
  {
    LispPtr value = new LispPtr();
    iEnvironment.GetVariable(aFunction, value);
    if (value.Get() == null)
      throw new YacasException("In @f(x), f is replaced by its value, but " + aFunction
          + " has no value.\nTo use the value of a variable in an expression, write (@x).");
  }

  private final LispEnvironment iEnvironment;
  private final Kind iKind;
  /// variables declared in the template, with their new names
  private final Map<String, String> iLocals = new HashMap<>();
  private boolean iRenamed = false;
}
