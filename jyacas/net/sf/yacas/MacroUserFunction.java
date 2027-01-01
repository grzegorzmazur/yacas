package net.sf.yacas;


class MacroUserFunction extends BranchingUserFunction
{
  public MacroUserFunction(LispPtr  aParameters) throws Exception
  {
    super(aParameters);
    LispIterator iter = new LispIterator(aParameters);
    int i=0;
    while (iter.GetObject() != null)
    {
        LispError.Check(iter.GetObject().String() != null,LispError.KLispErrCreatingUserFunction);
        iParameters.get(i).iHold = true;
        iter.GoNext();
        i++;
    }
    UnFence();
  }

  /// An error: the expansion is evaluated as if it were written in place of the
  /// call, so a macro has no variables of its own.
  @Override
  public void BindArgument(String aVariable) throws Exception
  {
    LispError.Check(false, LispError.KLispErrInvalidArg);
  }

  @Override
  public void Evaluate(LispPtr  aResult,LispEnvironment  aEnvironment,
                LispPtr  aArguments) throws Exception
  {
/*TODO fixme
    if (Traced())
    {
        LispPtr tr;
        tr.Set(LispSubList.New(aArguments.Get()));
        TraceShowEnter(aEnvironment,tr);
        tr.Set(null);
    }
*/
    try (TemplateExpander expander = new TemplateExpander(aEnvironment, TemplateExpander.Kind.MACRO))
    {
      LispPtr expansion = new LispPtr();
      if (ExpandCall(expansion, aEnvironment, aArguments, expander))
        aEnvironment.iEvaluator.Eval(aEnvironment, aResult, expansion);
      else
        aResult.Set(expansion.Get());
    }
/*TODO fixme
    if (Traced())
    {
        LispPtr tr;
        tr.Set(LispSubList.New(aArguments.Get()));
        TraceShowLeave(aEnvironment, aResult,tr);
        tr.Set(null);
    }
*/
  }

  // Expand a call without evaluating the result, which is the body of the
  // first rule that matches with the arguments filled in. If there is no such
  // rule, the result is the call itself and false is returned. aExpander has
  // to be kept open until the result has been evaluated.
  public boolean Expand(LispPtr aResult, LispEnvironment aEnvironment,
                        LispPtr aArguments, TemplateExpander aExpander) throws Exception
  {
    return ExpandCall(aResult, aEnvironment, aArguments, aExpander);
  }

  private boolean ExpandCall(LispPtr aResult, LispEnvironment aEnvironment,
                             LispPtr aArguments, TemplateExpander aExpander) throws Exception
  {
    int arity = Arity();
    int i;

    LispIterator iter = new LispIterator(aArguments);
    iter.GoNext();

    // unrollable arguments
    LispPtr[] arguments;
    if (arity==0)
        arguments = null;
    else
    {
        LispError.LISPASSERT(arity>0);
        arguments = new LispPtr[arity];
    }

    // Walk over all arguments, evaluating them as necessary
    for (i=0;i<arity;i++)
    {
        arguments[i] = new LispPtr();
        LispError.Check(iter.GetObject() != null, LispError.KLispErrWrongNumberOfArgs);
        if (iParameters.get(i).iHold)
        {
          arguments[i].Set(iter.GetObject().Copy(false));
        }
        else
        {
            LispError.Check(iter.Ptr() != null, LispError.KLispErrWrongNumberOfArgs);
            aEnvironment.iEvaluator.Eval(aEnvironment, arguments[i], iter.Ptr());
        }
        iter.GoNext();
    }
/*TODO fixme
    if (Traced())
    {
        LispIterator iter = new LispIterator(aArguments);
        iter.GoNext();
        for (i=0;i<arity;i++)
        {
            TraceShowArg(aEnvironment,*iter.Ptr(),
                  arguments[i]);

            iter.GoNext();
        }
    }
*/
    {
      // declare a new local stack.
      aEnvironment.PushLocalFrame(false);
      try
      {
        // define the local variables.
        for (i=0;i<arity;i++)
        {
            String variable = iParameters.get(i).iParameter;
            // set the variable to the new value
            aEnvironment.NewLocal(variable,arguments[i].Get());
        }

        // walk the rules database, returning the expanded body if the
        // predicate is true.
        UserStackInformation st = aEnvironment.iEvaluator.StackInformation();
        for (i=0;i<iRules.size();)
        {
            BranchRuleBase thisRule = iRules.get(i);
//TODO remove            CHECKPTR(thisRule);
            LispError.LISPASSERT(thisRule != null);

            st.iRulePrecedence = thisRule.Precedence();
            boolean matches = thisRule.Matches(aEnvironment, arguments);
            if (matches)
            {
                st.iSide = 1;

                aExpander.Expand(aResult, thisRule.Body());
                return true;
            }

            i = NextRule(i, thisRule);
        }
      }
      catch (Exception e)
      {
        throw e;
      }
      finally
      {
        aEnvironment.PopLocalFrame();
      }
    }

    // No predicate was true: return a new expression with the evaluated
    // arguments.
    LispPtr full = new LispPtr();
    full.Set(aArguments.Get().Copy(false));
    if (arity == 0)
    {
        full.Get().Next().Set(null);
    }
    else
    {
        full.Get().Next().Set(arguments[0].Get());
        for (i=0;i<arity-1;i++)
        {
            arguments[i].Get().Next().Set(arguments[i+1].Get());
        }
    }
    aResult.Set(LispSubList.New(full.Get()));
    return false;
  }
}

