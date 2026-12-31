package net.sf.yacas;

import java.io.StringWriter;
import java.io.Writer;
import java.nio.file.Files;
import java.nio.file.Paths;


class LispStandard
{
  static boolean IsNumber(String ptr, boolean aAllowFloat)
  {
    int pos = 0;
    if (ptr.charAt(pos) == '-' || ptr.charAt(pos) == '+')
        pos++;

    int nrDigits=0;
    int index=0;
    if (pos+index == ptr.length())
      return false;
    while(ptr.charAt(pos+index) >= '0' && ptr.charAt(pos+index) <= '9')
    {
        nrDigits++;
        index++;
        if (pos+index == ptr.length())
          return true;
    }
    if (ptr.charAt(pos+index) == '.')
    {
        if (!aAllowFloat)
            return false;
        index++;
        if (pos+index == ptr.length())
          return nrDigits > 0; // . is an operator
        while(ptr.charAt(pos+index) >= '0' && ptr.charAt(pos+index) <= '9')
        {
            nrDigits++;
            index++;
            if (pos+index == ptr.length())
              return true;
        }
    }
    if (nrDigits == 0)
        return false;
    if (ptr.charAt(pos+index) == 'e' || ptr.charAt(pos+index) == 'E')
    {
        if (!aAllowFloat)
            return false;
        index++;
        if (pos+index == ptr.length())
          return true;
        if (ptr.charAt(pos+index) == '-' || ptr.charAt(pos+index) == '+') index++;
        while(ptr.charAt(pos+index) >= '0' && ptr.charAt(pos+index) <= '9')
        {
          index++;
          if (pos+index == ptr.length())
            return true;
        }
    }
    return ptr.length() == (pos+index);
  }

  static int InternalListLength(LispPtr aOriginal) throws Exception
  {
    LispIterator iter = new LispIterator(aOriginal);
    int length = 0;
    while (iter.GetObject() != null)
    {
      iter.GoNext();
      length++;
    }
    return length;
  }
  static void InternalReverseList(LispPtr aResult, LispPtr aOriginal)
  {
    LispPtr iter = new LispPtr(aOriginal);
    LispPtr previous = new LispPtr();
    LispPtr tail = new LispPtr();
    tail.Set(aOriginal.Get());

    while (iter.Get() != null)
    {
      tail.Set(iter.Get().Next().Get());
      iter.Get().Next().Set(previous.Get());
      previous.Set(iter.Get());
      iter.Set(tail.Get());
    }
    aResult.Set(previous.Get());
  }

  public static void ReturnUnEvaluated(LispPtr aResult,LispPtr aArguments, LispEnvironment aEnvironment) throws Exception
  {
    LispPtr full = new LispPtr();
    full.Set(aArguments.Get().Copy(false));
    aResult.Set(LispSubList.New(full.Get()));

    LispIterator iter = new LispIterator(aArguments);
    iter.GoNext();

    while (iter.GetObject() != null)
    {
      LispPtr next = new LispPtr();
      aEnvironment.iEvaluator.Eval(aEnvironment, next, iter.Ptr());
      full.Get().Next().Set(next.Get());
      full.Set(next.Get());
      iter.GoNext();
    }
    full.Get().Next().Set(null);
  }




  public static void InternalApplyString(LispEnvironment aEnvironment, LispPtr aResult,
                 String aOperator,LispPtr aArgs) throws Exception
  {
    LispError.Check(InternalIsString(aOperator),LispError.KLispErrNotString);

    LispObject head =
        LispAtom.New(aEnvironment,SymbolName(aEnvironment, aOperator));
    head.Next().Set(aArgs.Get());
    LispPtr body = new LispPtr();
    body.Set(LispSubList.New(head));
    aEnvironment.iEvaluator.Eval(aEnvironment, aResult, body);
  }

  /// Like InternalApplyString(), but aArgs are values: the function gets them as
  /// they are, they aren't evaluated again. Builtin functions such as And, which
  /// get their arguments unevaluated and evaluate them on their own, still do.
  public static void InternalApplyValues(LispEnvironment aEnvironment, LispPtr aResult,
                 String aOperator,LispPtr aArgs) throws Exception
  {
    LispError.Check(InternalIsString(aOperator),LispError.KLispErrNotString);

    String name = SymbolName(aEnvironment, aOperator);
    LispPtr call = new LispPtr();
    call.Set(LispAtom.New(aEnvironment, name));
    call.Get().Next().Set(aArgs.Get());

    // If the function isn't defined, all the arguments are evaluated.
    EvalFuncBase function = aEnvironment.CoreCommands().get(name);
    if (function == null)
      function = BasicEvaluator.GetUserFunction(aEnvironment, call);

    LispObject last = call.Get();
    int index = 0;
    for (LispIterator iter = new LispIterator(aArgs); iter.GetObject() != null; iter.GoNext())
    {
      LispObject argument = iter.GetObject().Copy(false);
      if (function == null || !function.HoldsArgument(index))
      {
        LispObject hold = LispAtom.New(aEnvironment, "Hold");
        hold.Next().Set(argument);
        argument = LispSubList.New(hold);
      }
      last.Next().Set(argument);
      last = argument;
      index++;
    }

    LispPtr body = new LispPtr();
    body.Set(LispSubList.New(call.Get()));
    aEnvironment.iEvaluator.Eval(aEnvironment, aResult, body);
  }

  public static void InternalApplyPure(LispPtr oper,LispPtr args2,LispPtr aResult, LispEnvironment aEnvironment) throws Exception
  {
      LispError.Check(oper.Get().SubList() != null,LispError.KLispErrInvalidArg);
      LispError.Check(oper.Get().SubList().Get() != null,LispError.KLispErrInvalidArg);
      LispPtr oper2 = new LispPtr();
      oper2.Set(oper.Get().SubList().Get().Next().Get());
      LispError.Check(oper2.Get() != null,LispError.KLispErrInvalidArg);

      LispPtr body = new LispPtr();
      body.Set(oper2.Get().Next().Get());
      LispError.Check(body.Get() != null,LispError.KLispErrInvalidArg);

      LispError.Check(oper2.Get().SubList() != null,LispError.KLispErrInvalidArg);
      LispError.Check(oper2.Get().SubList().Get() != null,LispError.KLispErrInvalidArg);
      oper2.Set(oper2.Get().SubList().Get().Next().Get());

      aEnvironment.PushLocalFrame(false);
      try
      {
        while (oper2.Get() != null)
        {
            LispError.Check(args2.Get() != null,LispError.KLispErrInvalidArg);

            String var = oper2.Get().String();
            LispError.Check(var != null,LispError.KLispErrInvalidArg);
            LispPtr newly = new LispPtr();
            newly.Set(args2.Get().Copy(false));
            aEnvironment.NewLocal(var,newly.Get());
            oper2.Set(oper2.Get().Next().Get());
            args2.Set(args2.Get().Next().Get());
        }
        LispError.Check(args2.Get() == null,LispError.KLispErrInvalidArg);
        aEnvironment.iEvaluator.Eval(aEnvironment, aResult, body);
      }
      catch (YacasException e) { throw e; }
      finally { aEnvironment.PopLocalFrame(); }

  }

  public static void InternalTrue(LispEnvironment aEnvironment, LispPtr aResult) throws Exception
  {
    aResult.Set(aEnvironment.iTrue.Copy(false));
  }

  public static void InternalFalse(LispEnvironment aEnvironment, LispPtr aResult) throws Exception
  {
    aResult.Set(aEnvironment.iFalse.Copy(false));
  }
  public static void InternalBoolean(LispEnvironment aEnvironment, LispPtr aResult, boolean aValue) throws Exception
  {
    if (aValue)
    {
      InternalTrue(aEnvironment, aResult);
    }
    else
    {
      InternalFalse(aEnvironment, aResult);
    }
  }

  public static void InternalNth(LispPtr aResult, LispPtr aArg, int n) throws Exception
  {
    LispError.Check(aArg.Get() != null,LispError.KLispErrInvalidArg);
    LispError.Check(aArg.Get().SubList() != null,LispError.KLispErrInvalidArg);
    LispError.Check(n>=0,LispError.KLispErrInvalidArg);
    LispIterator iter = new LispIterator(aArg.Get().SubList());

    while (n>0)
    {
      LispError.Check(iter.GetObject() != null,LispError.KLispErrInvalidArg);
      iter.GoNext();
      n--;
    }
    LispError.Check(iter.GetObject() != null,LispError.KLispErrInvalidArg);
    aResult.Set(iter.GetObject().Copy(false));
  }


  public static void InternalTail(LispPtr aResult, LispPtr aArg) throws Exception
  {
    LispError.Check(aArg.Get() != null,LispError.KLispErrInvalidArg);
    LispError.Check(aArg.Get().SubList() != null,LispError.KLispErrInvalidArg);

    LispPtr iter = aArg.Get().SubList();

    LispError.Check(iter.Get() != null,LispError.KLispErrInvalidArg);
    aResult.Set(LispSubList.New(iter.Get().Next().Get()));
  }

  public static boolean IsTrue(LispEnvironment aEnvironment, LispPtr aExpression) throws Exception
  {
    LispError.LISPASSERT(aExpression.Get() != null);
    return aExpression.Get().String() == aEnvironment.iTrue.String();
  }
  public static boolean IsFalse(LispEnvironment aEnvironment, LispPtr aExpression) throws Exception
  {
    LispError.LISPASSERT(aExpression.Get() != null);
    return aExpression.Get().String() == aEnvironment.iFalse.String();
  }

  public static String SymbolName(LispEnvironment aEnvironment, String aSymbol)
  {
    if (aSymbol.charAt(0) == '\"')
    {
      return aEnvironment.HashTable().LookUpUnStringify(aSymbol);
    }
    else
    {
      return aEnvironment.HashTable().LookUp(aSymbol);
    }
  }

  public static boolean InternalIsList(LispPtr aPtr) throws Exception
  {
    if (aPtr.Get() == null)
        return false;
    if (aPtr.Get().SubList() == null)
        return false;
    if (aPtr.Get().SubList().Get() == null)
        return false;
      //TODO this StrEqual is far from perfect. We could pass in a LispEnvironment object...
      // the head has no name if it is an expression, as in (a+b)(x)
          return "List".equals(aPtr.Get().SubList().Get().String());
  }

  public static boolean InternalIsString(String aOriginal)
  {
    if (aOriginal != null)
      if (aOriginal.charAt(0) == '\"')
        if (aOriginal.charAt(aOriginal.length()-1) == '\"')
          return true;
    return false;
  }

  public static void InternalNot(LispPtr aResult, LispEnvironment aEnvironment, LispPtr aExpression) throws Exception
  {
    if (IsTrue(aEnvironment, aExpression))
    {
        InternalFalse(aEnvironment,aResult);
    }
    else
    {
        LispError.Check(IsFalse(aEnvironment, aExpression),LispError.KLispErrInvalidArg);
        InternalTrue(aEnvironment,aResult);
    }
  }

  public static void InternalFlatCopy(LispPtr aResult, LispPtr aOriginal) throws Exception
  {
    LispIterator orig = new LispIterator(aOriginal);
    LispIterator res = new LispIterator(aResult);

    while (orig.GetObject() != null)
    {
      res.Ptr().Set(orig.GetObject().Copy(false));
      orig.GoNext();
      res.GoNext();
    }
  }

    public static boolean InternalStrictTotalOrder(LispEnvironment env, LispPtr e1, LispPtr e2) throws Exception
    {
        if (e1.Get() == e2.Get()) {
            return false;
        }

        if (e1.Get() == null && e2.Get() != null) {
            return true;
        }

        if (e1.Get() != null && e2.Get() == null) {
            return false;
        }

        BigNumber n1 = e1.Get().Number(env.Precision());
        BigNumber n2 = e2.Get().Number(env.Precision());

        if (n1 != null && n2 == null) {
            return true;
        }

        if (n1 == null && n2 != null) {
            return false;
        }

        if (n1 != null && n2 != null) {
            if (n1.LessThan(n2)) {
                return true;
            }
            if (!n1.Equals(n2)) {
                return false;
            }
            return InternalStrictTotalOrder(env, e1.Get().Next(), e2.Get().Next());
        }

        String s1 = e1.Get().String();
        String s2 = e2.Get().String();

        if (s1 != null && s2 == null) {
            return true;
        }

        if (s1 == null && s2 != null) {
            return false;
        }

        if (s1 != null && s2 != null) {
            int c = s1.compareTo(s2);

            if (c != 0) {
                return c < 0;
            }

            return InternalStrictTotalOrder(env, e1.Get().Next(), e2.Get().Next());
        }

        LispPtr l1 = e1.Get().SubList();
        LispPtr l2 = e2.Get().SubList();

        if (l1 != null && l2 == null) {
            return true;
        }

        if (l1 == null && l2 != null) {
            return false;
        }

        if (l1 != null && l2 != null) {
            LispIterator i1 = new LispIterator(l1);
            LispIterator i2 = new LispIterator(l2);

            while (i1.GetObject() != null && i2.GetObject() != null) {
                LispPtr p1 = i1.Ptr();
                LispPtr p2 = i2.Ptr();

                if (InternalEquals(env, p1, p2)) {
                    i1.GoNext();
                    i2.GoNext();

                    continue;
                }

                return InternalStrictTotalOrder(env, p1, p2);
            }

            if (i1.GetObject() != null) {
                return false;
            }

            if (i2.GetObject() != null) {
                return true;
            }

            return false;
        }

        GenericClass g1 = e1.Get().Generic();
        GenericClass g2 = e2.Get().Generic();

        return g1 != null && g2 != null && g1.Number() < g2.Number();
    }

  public static boolean InternalEquals(LispEnvironment aEnvironment, LispPtr aExpression1, LispPtr aExpression2) throws Exception
  {
    // Handle pointers to same, or null
    if (aExpression1.Get() == aExpression2.Get())
    {
        return true;
    }

    BigNumber n1 = aExpression1.Get().Number(aEnvironment.Precision());
    BigNumber n2 = aExpression2.Get().Number(aEnvironment.Precision());
    if (!(n1 == null && n2 == null) )
    {
        if (n1 == n2)
        {
            return true;
        }
        if (n1 == null) return false;
        if (n2 == null) return false;
        return n1.Equals(n2);
    }

    //Pointers to strings should be the same
    if (aExpression1.Get().String() != aExpression2.Get().String())
    {
        return false;
    }

    // Handle same sublists, or null. Generic objects can be changed, so each
    // of them is equal only to itself.
    if (aExpression1.Get().SubList() == aExpression2.Get().SubList())
    {
        return aExpression1.Get().Generic() == aExpression2.Get().Generic();
    }

    // Now check the sublists
    if (aExpression1.Get().SubList() != null)
    {
        if (aExpression2.Get().SubList() == null)
        {
            return false;
        }
        LispIterator iter1 = new LispIterator(aExpression1.Get().SubList());
        LispIterator iter2 = new LispIterator(aExpression2.Get().SubList());

        while (iter1.GetObject() != null && iter2.GetObject() != null)
        {
            // compare two list elements
            if (!InternalEquals(aEnvironment, iter1.Ptr(),iter2.Ptr()))
            {
                return false;
            }

            // Step to next
            iter1.GoNext();
            iter2.GoNext();
        }
        // Lists don't have the same length
        // Same!
                return iter1.GetObject() == iter2.GetObject();
    }

    // expressions sublists are not the same!
    return false;
  }





  public static void InternalSubstitute(LispPtr aTarget, LispPtr aSource, SubstBehaviourBase aBehaviour) throws Exception
  {
    LispObject object = aSource.Get();
    LispError.LISPASSERT(object != null);
    if (!aBehaviour.Matches(aTarget,aSource))
    {
      LispPtr oldList = object.SubList();
      if (oldList != null)
      {
        LispPtr newList = new LispPtr();
        LispPtr next = newList;
        while (oldList.Get() != null)
        {
          InternalSubstitute(next, oldList, aBehaviour);
          oldList = oldList.Get().Next();
          next = next.Get().Next();
        }
        aTarget.Set(LispSubList.New(newList.Get()));
      }
      else
      {
        aTarget.Set(object.Copy(false));
      }
    }
  }

  public static String InternalUnstringify(String aOriginal) throws Exception
  {
    LispError.Check(aOriginal != null,LispError.KLispErrInvalidArg);
    LispError.Check(aOriginal.charAt(0) == '\"',LispError.KLispErrInvalidArg);
    int nrc=aOriginal.length()-1;
    LispError.Check(aOriginal.charAt(nrc) == '\"',LispError.KLispErrInvalidArg);
    return aOriginal.substring(1,nrc);
  }




  public static void DoInternalLoad(LispEnvironment aEnvironment,LispInput aInput) throws Exception
  {
    LispInput previous = aEnvironment.iCurrentInput;
    try
    {
      aEnvironment.iCurrentInput = aInput;
      // TODO make "EndOfFile" a global thing
      // read-parse-eval to the end of file
      String eof = aEnvironment.HashTable().LookUp("EndOfFile");
      boolean endoffile = false;
      InfixParser parser = new InfixParser(new LispTokenizer(),
                         aEnvironment.iCurrentInput, aEnvironment,
                         aEnvironment.iPrefixOperators, aEnvironment.iInfixOperators,
                         aEnvironment.iPostfixOperators, aEnvironment.iBodiedOperators);
      LispPtr readIn =new LispPtr();
      while (!endoffile)
      {
        // Read expression
        parser.Parse(readIn);

        LispError.Check(readIn.Get() != null, LispError.KLispErrReadingFile);
        // Check for end of file
        if (readIn.Get().String() == eof)
        {
          endoffile = true;
        }
        // Else evaluate
        else
        {
          LispPtr result = new LispPtr();
          aEnvironment.iEvaluator.Eval(aEnvironment, result, readIn);
        }
      }
    }
    catch (Exception e)
    {
      throw e;
    }
    finally
    {
      aEnvironment.iCurrentInput = previous;
    }
  }



  public static void InternalLoad(LispEnvironment aEnvironment,String aFileName) throws Exception
  {
    String oper = InternalUnstringify(aFileName);

    String hashedname = aEnvironment.HashTable().LookUp(oper);

    InputStatus oldstatus = new InputStatus(aEnvironment.iInputStatus);
    aEnvironment.iInputStatus.SetTo(hashedname);
    try
    {
      // Open file
      LispInput newInput = // new StdFileInput(hashedname, aEnvironment.iInputStatus);
          OpenInputFile(aEnvironment, aEnvironment.iInputDirectories, hashedname, aEnvironment.iInputStatus);

      LispError.Check(newInput != null, LispError.KLispErrFileNotFound);
      DoInternalLoad(aEnvironment,newInput);
    }
    catch (Exception e)
    {
      throw e;
    }
    finally
    {
      aEnvironment.iInputStatus.RestoreFrom(oldstatus);
    }
  }

  public static void InternalUse(LispEnvironment aEnvironment,String aFileName) throws Exception
  {
    LispDefFile def = aEnvironment.iDefFiles.File(aFileName);
    if (!def.IsLoaded())
    {
      def.SetLoaded();

      for (String s: def.symbols)
          aEnvironment.UnProtect(s);

      InternalLoad(aEnvironment,aFileName);

      for (String s: def.symbols)
          aEnvironment.Protect(s);
    }
  }

    public static void DoPatchString(String unpatchedString,
                                     Writer aOutput,
                                     LispEnvironment aEnvironment) throws Exception
    {
        String[] tags = unpatchedString.split("\\?\\>");
        if (tags.length > 1) {
            for (int x = 0; x < tags.length; x++) {
                String[] tag = tags[x].split("\\<\\?");
                if (tag.length > 1) {
                    aOutput.write(tag[0]);
                    if (!tag[0].isEmpty())
                        aEnvironment.iCurrentPrinter.RememberLastChar(tag[0].charAt(tag[0].length() - 1));
                    String scriptCode = tag[1].trim();
                    StringBuffer scriptCodeBuffer =
                        new StringBuffer(scriptCode);
                    StringInput scriptStream =
                        new StringInput(scriptCodeBuffer, aEnvironment.iInputStatus);
                    Writer previous = aEnvironment.iCurrentOutput;
                    try {
                        aEnvironment.iCurrentOutput = aOutput;
                        LispStandard.DoInternalLoad(aEnvironment, scriptStream);
                    } catch(Exception e) {
                        throw e;
                    } finally {
                        aEnvironment.iCurrentOutput = previous;
                    }
                }
            }
            aOutput.write(tags[tags.length - 1]);
        } else {
            aOutput.write(unpatchedString);
        }
    }

    public static void InternalPatchLoad(LispEnvironment aEnvironment, String aFileName) throws Exception
    {
        String fname = InternalUnstringify(aFileName);

        InputStatus oldstatus = new InputStatus(aEnvironment.iInputStatus);
        aEnvironment.iInputStatus.SetTo(fname);
        try {
            String path = InternalFindFile(fname, aEnvironment.iInputDirectories);
            LispError.Check(Files.exists(Paths.get(path)), LispError.KLispErrFileNotFound);

            byte[] encoded = Files.readAllBytes(Paths.get(path));
            String content = new String(encoded);

            LispStandard.DoPatchString(content, aEnvironment.iCurrentOutput, aEnvironment);
        }
        catch (Exception e) {
            throw e;
        }
        finally {
            aEnvironment.iInputStatus.RestoreFrom(oldstatus);
        }
    }


  static String PrintExpression(LispPtr aExpression,
                      LispEnvironment aEnvironment,
                      int aMaxChars) throws Exception
  {
    StringWriter newOutput = new StringWriter();
    InfixPrinter infixprinter = new InfixPrinter(aEnvironment.iPrefixOperators,
                              aEnvironment.iInfixOperators,
                              aEnvironment.iPostfixOperators,
                              aEnvironment.iBodiedOperators);
    infixprinter.Print(aExpression, newOutput, aEnvironment);
    StringBuilder result = new StringBuilder(newOutput.toString());
    if (aMaxChars > 0 && result.length()>aMaxChars)
    {
      result.delete(aMaxChars,result.length());
      result.append("...");
    }
    return result.toString();
  }


  public static LispInput OpenInputFile(String aFileName, InputStatus aInputStatus) throws Exception
  {
    try
    {
      if (zipFile != null)
      {
        java.util.zip.ZipEntry e = zipFile.getEntry("scripts/" + aFileName);
        if (e != null)
        {
          java.io.InputStream s = zipFile.getInputStream(e);
          return new StdFileInput(s, aInputStatus);
        }
      }

      if (aFileName.substring(0,4).equals("jar:"))
      {
        return new JarInputFile(aFileName, aInputStatus);
      }
      else
      {
        return new StdFileInput(aFileName, aInputStatus);
      }
    }
    catch (Exception e)
    {
    }
    return null;
  }

  public static LispInput OpenInputFile(LispEnvironment aEnvironment,
      InputDirectories aInputDirectories, String aFileName,
      InputStatus aInputStatus) throws Exception
  {
    String othername = aFileName;
    int i = 0;
    LispInput f = OpenInputFile(othername, aInputStatus);
    while (f == null && i<aInputDirectories.size())
    {
      othername = aInputDirectories.get(i) + aFileName;
      f = OpenInputFile(othername, aInputStatus);
      i++;
    }
    return f;
  }


  public static String InternalFindFile(String aFileName, InputDirectories aInputDirectories) throws Exception
  {
    InputStatus inputStatus = new InputStatus();
    String othername = aFileName;
    int i = 0;
    LispInput f = OpenInputFile(othername, inputStatus);
    if (f != null) return othername;
    while (i<aInputDirectories.size())
    {
      othername = aInputDirectories.get(i) + aFileName;
      f = OpenInputFile(othername, inputStatus);
      if (f != null) return othername;
      i++;
    }
    return "";
  }

  public static java.util.zip.ZipFile zipFile = null;


  private static void DoLoadDefFile(LispEnvironment aEnvironment, LispInput aInput,
                            LispDefFile def) throws Exception
  {
    LispInput previous = aEnvironment.iCurrentInput;
    try
    {
      aEnvironment.iCurrentInput = aInput;
      String eof = aEnvironment.HashTable().LookUp("EndOfFile");
      String end = aEnvironment.HashTable().LookUp("}");
      boolean endoffile = false;

      LispTokenizer tok = new LispTokenizer();

      while (!endoffile)
      {
        // Read expression
        String token = tok.NextToken(aEnvironment.iCurrentInput, aEnvironment.HashTable());

        // Check for end of file
        if (token == eof || token == end)
        {
            endoffile = true;
        }
        // Else evaluate
        else
        {
            String str = token;
            LispMultiUserFunction multiUser = aEnvironment.MultiUserFunction(str);
            if (multiUser.iFileToOpen!=null)
            {
              throw new YacasException("["+str+"]"+"] : def file already chosen: "+multiUser.iFileToOpen.iFileName);
            }
            multiUser.iFileToOpen = def;

            def.symbols.add(token);
            aEnvironment.Protect(token);
        }
      }
    }
    catch (Exception e)
    {
      throw e;
    }
    finally
    {
      aEnvironment.iCurrentInput = previous;
    }
  }


  public static void LoadDefFile(LispEnvironment aEnvironment, String aFileName) throws Exception
  {
    LispError.LISPASSERT(aFileName!=null);

    String flatfile = InternalUnstringify(aFileName) + ".def";
    LispDefFile def = aEnvironment.iDefFiles.File(aFileName);

    String hashedname = aEnvironment.HashTable().LookUp(flatfile);

    InputStatus oldstatus = aEnvironment.iInputStatus;
    aEnvironment.iInputStatus.SetTo(hashedname);

    {
      LispInput newInput = // new StdFileInput(hashedname, aEnvironment.iInputStatus);
          OpenInputFile(aEnvironment, aEnvironment.iInputDirectories, hashedname, aEnvironment.iInputStatus);
      LispError.Check(newInput != null, LispError.KLispErrFileNotFound);
      DoLoadDefFile(aEnvironment, newInput,def);
    }
    aEnvironment.iInputStatus.RestoreFrom(oldstatus);
  }






















  //////////////////////////////////////////////////
  ///// bits_to_digits and digits_to_bits implementation
  //////////////////////////////////////////////////

  // lookup table for transforming the number of digits

  static int log2_table_size = 32;
  // report the table size
  int log2_table_range()
  {
    return log2_table_size;
  }

  // A lookup table of Ln(n)/Ln(2) for n = 1 .. 32.
  // Generated by: PrintList(N(Ln(1 .. 32)/Ln(2)), ",") at precision 40
  static double log2_table[] =
    {
    0.,
    1.,
    1.5849625007211561814537389439478165087598,
    2.,
    2.3219280948873623478703194294893901758648,
    2.5849625007211561814537389439478165087598,
    2.807354922057604107441969317231830808641,
    3.,
    3.1699250014423123629074778878956330175196,
    3.3219280948873623478703194294893901758648,
    3.4594316186372972561993630467257929587032,
    3.5849625007211561814537389439478165087598,
    3.7004397181410921603968126542566947336284,
    3.807354922057604107441969317231830808641,
    3.9068905956085185293240583734372066846246,
    4.,
    4.0874628412503394082540660108104043540112,
    4.1699250014423123629074778878956330175196,
    4.2479275134435854937935194229068344226935,
    4.3219280948873623478703194294893901758648,
    4.3923174227787602888957082611796473174008,
    4.4594316186372972561993630467257929587032,
    4.5235619560570128722941482441626688444988,
    4.5849625007211561814537389439478165087598,
    4.6438561897747246957406388589787803517296,
    4.7004397181410921603968126542566947336284,
    4.7548875021634685443612168318434495262794,
    4.807354922057604107441969317231830808641,
    4.8579809951275721207197733246279847624768,
    4.9068905956085185293240583734372066846246,
    4.9541963103868752088061235991755544235489,
    5.
    };

  // table look-up of small integer logarithms, for converting the number of digits to binary and back
  static double log2_table_lookup(int n) throws Exception
  {
      if (n<=log2_table_size && n>=2)
        return log2_table[n-1];
      else
      {
        throw new YacasException("log2_table_lookup: error: invalid argument "+n);
      }
  }
  // convert the number of digits in given base to the number of bits, and back.
  // need to round the number of digits.
  // to make sure that there is no hysteresis, we round upwards on digits_to_bits but round down on bits_to_digits
  static long digits_to_bits(long digits, int base) throws Exception
  {
    return (long)Math.ceil(digits*log2_table_lookup(base));
  }

  static long bits_to_digits(long bits, int base) throws Exception
  {
    return (long)Math.floor(bits/log2_table_lookup(base));
  }




}


