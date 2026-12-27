package net.sf.yacas;


class ParsedObject
{
  public ParsedObject(InfixParser aParser)
  {
    iParser = aParser;
    iError = false;
    iEndOfFile = false;
    iLookAhead = null;
  }
  public void Parse() throws Exception
  {
    ReadToken();
    if (iEndOfFile)
    {
        iResult.Set(iParser.iEnvironment.iEndOfFile.Copy(true));
        return;
    }

    ReadExpression(InfixPrinter.KMaxPrecedence);  // least precedence

    if (iLookAhead != iParser.iEnvironment.iEndStatement.String())
    {
      Fail();
    }
    if (iError)
    {
      while (iLookAhead.length() > 0 && iLookAhead != iParser.iEnvironment.iEndStatement.String())
      {
        ReadToken();
      }
    }

    if (iError)
    {
      iResult.Set(null);
    }
    LispError.Check(!iError,LispError.KLispErrInvalidExpression);
  }
  void ReadToken() throws Exception
  {
    // Get token.
    iLookAhead = iParser.iTokenizer.NextToken(iParser.iInput,
                                              iParser.iEnvironment.HashTable());
    if (iLookAhead.length() == 0)
        iEndOfFile=true;
  }
  void MatchToken(String aToken) throws Exception
  {
    if (aToken != iLookAhead)
      Fail();
    ReadToken();
  }
  void ReadExpression(int depth) throws Exception
  {
    ReadAtom();

    for(;;)
    {
        //Handle special case: a[b]. a is matched with lowest precedence!!
        if (iLookAhead == iParser.iEnvironment.iProgOpen.String())
        {
            // Match opening bracket
            MatchToken(iLookAhead);
            // Read "index" argument
            ReadExpression(InfixPrinter.KMaxPrecedence);
            // Match closing bracket
            if (iLookAhead != iParser.iEnvironment.iProgClose.String())
            {
                LispError.RaiseError("Expecting a ] close bracket for program block, but got "+iLookAhead+" instead");
                return;
            }
            MatchToken(iLookAhead);
            // Build into Ntn(...)
            String theOperator = iParser.iEnvironment.iNth.String();
            InsertAtom(theOperator);
            Combine(2);
            ReadPostfixOperators();
        }
        else
        {
            LispInFixOperator op = iParser.iInfixOperators.get(iLookAhead);
            if (op == null)
                return;
            if (depth < op.iPrecedence)
                return;
            int upper=op.iPrecedence;
            if (op.iRightAssociative == 0)
                upper--;
            GetOtherSide(2,upper);
        }
    }
  }
  // Does aToken begin with one of aOperators?
  boolean BeginsWithOperator(LispOperators aOperators, String aToken)
  {
    for (int len = aToken.length(); len > 0; len--)
      if (aOperators.get(aToken.substring(0,len)) != null)
        return true;
    return false;
  }
  // Does an operand begin immediately after the token?
  boolean OperandFollows(boolean aAfterOperand) throws Exception
  {
    if (iParser.iInput.EndOfStream())
      return false;
    char c = iParser.iInput.Peek();
    // ++(a) is a call of the function ++, but b++(a) is a sum
    return LispTokenizer.IsAlNum(c) || c == '{' || c == '"' || (aAfterOperand && c == '(');
  }
  // Operators next to each other are read as one token, "!-" in n!-1 for
  // instance. If the token can't be an operator here, but begins with one that
  // can be here and be followed by the rest, keep only this operator and leave
  // the rest to be read again. The longest such operator is taken.
  void SplitOperators(boolean aAfterOperand) throws Exception
  {
    LispOperators prefix = iParser.iPrefixOperators;
    LispOperators infix = iParser.iInfixOperators;
    LispOperators postfix = iParser.iPostfixOperators;

    if (iLookAhead.length() == 0 || !LispTokenizer.IsSymbolic(iLookAhead.charAt(0)))
      return;

    if ((aAfterOperand ? infix : prefix).get(iLookAhead) != null)
      return;

    // -- is the postfix operator in a-- and a symbol in {++, --}, but not an
    // operator in a--b and --b
    if ((postfix.get(iLookAhead) != null || infix.get(iLookAhead) != null) &&
        !OperandFollows(aAfterOperand))
      return;

    for (int len = iLookAhead.length() - 1; len > 0; len--)
    {
      String op = iLookAhead.substring(0,len);
      String rest = iLookAhead.substring(len);

      boolean found = aAfterOperand
        ? (infix.get(op) != null && BeginsWithOperator(prefix, rest)) ||
          (postfix.get(op) != null &&
           (BeginsWithOperator(infix, rest) || BeginsWithOperator(postfix, rest)))
        : prefix.get(op) != null && BeginsWithOperator(prefix, rest);

      if (found)
      {
        iLookAhead = iParser.iEnvironment.HashTable().LookUp(op);
        LispInput input = iParser.iInput;
        input.SetPosition(input.Position() - rest.length());
        return;
      }
    }
  }
  void ReadPostfixOperators() throws Exception
  {
    for (;;)
    {
      SplitOperators(true);
      if (iParser.iPostfixOperators.get(iLookAhead) == null)
        return;
      InsertAtom(iLookAhead);
      MatchToken(iLookAhead);
      Combine(1);
    }
  }
  void ReadAtom() throws Exception
  {
    LispInFixOperator op;
    SplitOperators(false);
    // Parse prefix operators
    op = iParser.iPrefixOperators.get(iLookAhead);
    if (op != null)
    {
        String theOperator = iLookAhead;
        MatchToken(iLookAhead);
        {
            ReadExpression(op.iPrecedence);
            InsertAtom(theOperator);
            Combine(1);
        }
    }
    // Else parse brackets
    else if (iLookAhead == iParser.iEnvironment.iBracketOpen.String())
    {
        MatchToken(iLookAhead);
        ReadExpression(InfixPrinter.KMaxPrecedence);  // least precedence
        MatchToken(iParser.iEnvironment.iBracketClose.String());
    }
    //Parse lists
    else if (iLookAhead == iParser.iEnvironment.iListOpen.String())
    {
        int nrargs=0;
        MatchToken(iLookAhead);
        while (iLookAhead != iParser.iEnvironment.iListClose.String())
        {
            ReadExpression(InfixPrinter.KMaxPrecedence);  // least precedence
            nrargs++;

            if (iLookAhead == iParser.iEnvironment.iComma.String())
            {
                MatchToken(iLookAhead);
            }
            else if (iLookAhead != iParser.iEnvironment.iListClose.String())
            {
                LispError.RaiseError("Expecting a } close bracket for a list, but got "+iLookAhead+" instead");
                return;
            }
        }
        MatchToken(iLookAhead);
        String theOperator = iParser.iEnvironment.iList.String();
        InsertAtom(theOperator);
        Combine(nrargs);

    }
    // Parse prog bodies
    else if (iLookAhead == iParser.iEnvironment.iProgOpen.String())
    {
        int nrargs=0;

        MatchToken(iLookAhead);
        while (iLookAhead != iParser.iEnvironment.iProgClose.String())
        {
            ReadExpression(InfixPrinter.KMaxPrecedence);  // least precedence
            nrargs++;

            if (iLookAhead == iParser.iEnvironment.iEndStatement.String())
            {
                MatchToken(iLookAhead);
            }
            else
            {
                LispError.RaiseError("Expecting ; end of statement in program block, but got "+iLookAhead+" instead");
                return;
            }
        }
        MatchToken(iLookAhead);
        String theOperator = iParser.iEnvironment.iProg.String();
        InsertAtom(theOperator);

        Combine(nrargs);
    }
    // Else we have an atom.
    else
    {
        String theOperator = iLookAhead;
        MatchToken(iLookAhead);

        int nrargs=-1;
        if (iLookAhead == iParser.iEnvironment.iBracketOpen.String())
        {
            nrargs=0;
            MatchToken(iLookAhead);
            while (iLookAhead != iParser.iEnvironment.iBracketClose.String())
            {
                ReadExpression(InfixPrinter.KMaxPrecedence);  // least precedence
                nrargs++;

                if (iLookAhead == iParser.iEnvironment.iComma.String())
                {
                    MatchToken(iLookAhead);
                }
                else if (iLookAhead != iParser.iEnvironment.iBracketClose.String())
                {
                    LispError.RaiseError("Expecting ) closing bracket for sub-expression, but got "+iLookAhead+" instead");
                    return;
                }
            }
            MatchToken(iLookAhead);

            op = iParser.iBodiedOperators.get(theOperator);
            if (op != null)
            {
                ReadExpression(op.iPrecedence); // InfixPrinter.KMaxPrecedence
                nrargs++;
            }
        }
        InsertAtom(theOperator);
        if (nrargs>=0)
            Combine(nrargs);

    }

    ReadPostfixOperators();
  }
  void GetOtherSide(int aNrArgsToCombine, int depth) throws Exception
  {
    String theOperator = iLookAhead;
    MatchToken(iLookAhead);
    ReadExpression(depth);
    InsertAtom(theOperator);
    Combine(aNrArgsToCombine);
  }
  void Combine(int aNrArgsToCombine) throws Exception
  {
    LispPtr subList = new LispPtr();
    subList.Set(LispSubList.New(iResult.Get()));
    LispIterator iter = new LispIterator(iResult);
    int i;
    for (i=0;i<aNrArgsToCombine;i++)
    {
      if (iter.GetObject() == null)
      {
        Fail();
        return;
      }
      iter.GoNext();
    }
    if (iter.GetObject() == null)
    {
      Fail();
      return;
    }
    subList.Get().Next().Set(iter.GetObject().Next().Get());
    iter.GetObject().Next().Set(null);

    LispStandard.InternalReverseList(subList.Get().SubList().Get().Next(),
                     subList.Get().SubList().Get().Next());
    iResult.Set(subList.Get());
  }
  void InsertAtom(String aString) throws Exception
  {
    LispPtr ptr = new LispPtr();
    ptr.Set(LispAtom.New(iParser.iEnvironment,aString));
    ptr.Get().Next().Set(iResult.Get());
    iResult.Set(ptr.Get());
  }
  void Fail()  throws Exception // called when parsing fails, raising an exception
  {
    iError = true;
    if (iLookAhead != null)
    {
      LispError.RaiseError("Error parsing expression, near token "+iLookAhead);
    }
    LispError.RaiseError("Error parsing expression");
  }

  InfixParser iParser;
  boolean iError;
  boolean iEndOfFile;
  String iLookAhead;

  public LispPtr iResult =  new LispPtr();
}
