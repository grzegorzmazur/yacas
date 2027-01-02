package net.sf.yacas;

import java.io.Writer;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import static net.sf.yacas.LispError.Check;

final class LispEnvironment
{
  //TODO FIXME

  LispEnvironment(Writer aCurrentOutput) throws Exception
  {
    iCurrentTokenizer = iDefaultTokenizer;
    iInitialOutput = aCurrentOutput;
    iCurrentOutput = aCurrentOutput;
    iCurrentPrinter = new InfixPrinter(iPrefixOperators, iInfixOperators, iPostfixOperators, iBodiedOperators);

    protected_symbols = new HashSet<>();

    iTrue = LispAtom.New(this,"True");
    iFalse = LispAtom.New(this,"False");

    Protect(iTrue.String());
    Protect(iFalse.String());

    iEndOfFile    = LispAtom.New(this,"EndOfFile");
    iEndStatement = LispAtom.New(this,";");
    iProgOpen     = LispAtom.New(this,"[");
    iProgClose    = LispAtom.New(this,"]");
    iNth          = LispAtom.New(this,"Nth");
    iBracketOpen  = LispAtom.New(this,"(");
    iBracketClose = LispAtom.New(this,")");
    iListOpen     = LispAtom.New(this,"{");
    iListClose    = LispAtom.New(this,"}");
    iComma        = LispAtom.New(this,",");
    iList         = LispAtom.New(this,"List");
    iProg         = LispAtom.New(this,"Prog");

    Protect(iList.String());
    Protect(iProg.String());

    Protect(iHashTable.LookUp("Infinity"));
    Protect(iHashTable.LookUp("Undefined"));

    iStack = new ArrayList<>();
    MathCommands mc = new MathCommands();
    mc.AddCommands(this);
    PushLocalFrame(true);
  }

  LispHashTable HashTable()
  {
    return iHashTable;
  }
  int Precision()
  {
    return iPrecision;
  }
  void SetPrecision(int aPrecision) throws Exception
  {
    iPrecision = aPrecision;    // precision in decimal digits
  }
  private int iPrecision = 10;

  /// true while an expression is evaluated by V
  boolean VerboseMode()
  {
    return iVerboseMode;
  }
  void SetVerboseMode(boolean aVerboseMode)
  {
    iVerboseMode = aVerboseMode;
  }
  private boolean iVerboseMode = false;

  /// true while an expression is evaluated by N, but not by NonN inside of it
  boolean NumericMode()
  {
    return iNumericMode;
  }
  void SetNumericMode(boolean aNumericMode)
  {
    iNumericMode = aNumericMode;
  }
  private boolean iNumericMode = false;

  /// What is known about symbols, such as x>0: a list whose elements can be any
  /// expressions, or null if nothing is known. An element is about the symbols
  /// which occur in it; the rest of its meaning is up to the library.
  LispObject Facts()
  {
    return iFacts;
  }
  /// aFacts is a list, which may be empty, or null
  void SetFacts(LispObject aFacts)
  {
    LispPtr list = aFacts != null ? aFacts.SubList() : null;
    iFacts = list != null && list.Get().Next().Get() != null ? aFacts : null;
  }
  private LispObject iFacts = null;

  // the expressions which give the values of the constants of numeric mode
  private final Map<String, LispPtr> iNumericConstants = new HashMap<>();

  /// In numeric mode, unless there is a variable with this name, the value of
  /// aName is that of aExpression at the current precision. The expression is
  /// evaluated each time, so it should keep its value itself.
  void SetNumericConstant(String aName, LispPtr aExpression)
  {
    iNumericConstants.put(aName, new LispPtr(aExpression));
  }

  private void GetNumericConstant(String aName, LispPtr aResult) throws Exception
  {
    LispPtr expression = iNumericConstants.get(aName);
    if (expression != null)
    {
      iEvaluator.Eval(this, aResult, expression);
    }
  }

  LispHashTable iHashTable = new LispHashTable();
  LispObject iTrue;
  LispObject iFalse;

  LispObject iEndOfFile;
  LispObject iEndStatement;
  LispObject iProgOpen;
  LispObject iProgClose;
  LispObject iNth;
  LispObject iBracketOpen;
  LispObject iBracketClose;
  LispObject iListOpen;
  LispObject iListClose;
  LispObject iComma;
  LispObject iList;
  LispObject iProg;

  LispOperators iPrefixOperators = new LispOperators();
  LispOperators iInfixOperators = new LispOperators();
  LispOperators iPostfixOperators = new LispOperators();
  LispOperators iBodiedOperators = new LispOperators();

  Set<String> protected_symbols;

  int iEvalDepth = 0;
  int iMaxEvalDepth = 1000;

  /// Number of expanded templates with local variables of their own which are
  /// being evaluated. See TemplateExpander.
  int iExpansionDepth = 0;

  ArrayList<LispPtr> iStack;

  public HashMap<String, YacasEvaluator> CoreCommands()
  {
    return iCoreCommands;
  }

  HashMap<String, YacasEvaluator> iCoreCommands = new HashMap<>();

  LispEvaluatorBase iEvaluator = new BasicEvaluator();







  LispPtr FindLocal(String aVariable) throws Exception
  {
    LispError.Check(iLocalsList != null,LispError.KLispErrInvalidStack);
//    Check(iLocalsList.iFirst != null,KLispErrInvalidStack);
    LispLocalVariable t = iLocalsList.iFirst;

    while (t != null)
    {
        if (t.iVariable == aVariable)
        {
            return t.iValue;
        }
        t = t.iNext;
    }
    return null;
  }

  void SetVariable(String aVariable, LispPtr aValue, boolean aGlobalLazyVariable) throws Exception
  {
    LispPtr local = FindLocal(aVariable);
    if (local != null)
    {
      local.Set(aValue.Get());
      return;
    }
    // FIXME: or should local variables be protected as well?
    Check(!IsProtected(aVariable), LispError.KLispErrSymbolProtected);

    LispGlobalVariable global = new LispGlobalVariable(aValue);
    iGlobals.put(aVariable, global);
    if (aGlobalLazyVariable)
    {
      global.iLazy = true;
    }
  }

  void GetVariable(String aVariable,LispPtr aResult) throws Exception
  {
    aResult.Set(null);
    LispPtr local = FindLocal(aVariable);
    if (local != null)
    {
      aResult.Set(local.Get());
      return;
    }
    LispGlobalVariable l = iGlobals.get(aVariable);
    if (l != null)
    {
      // what is calculated in numeric mode or from facts holds only there
      boolean keep = !iNumericMode && iFacts == null;
      if (l.iLazy && (!keep || !l.iEvaluated))
      {
        iEvaluator.Eval(this, aResult, l.iValue);
        // A numeric result depends on the precision, and must not replace
        // the exact one.
        if (keep)
        {
          l.iValue.Set(aResult.Get());
          l.iEvaluated = true;
        }
      }
      else
      {
        aResult.Set(l.iValue.Get());
      }
    }
    else if (iNumericMode)
    {
      GetNumericConstant(aVariable, aResult);
    }
  }

  void UnsetVariable(String aString) throws Exception
  {
    LispPtr local = FindLocal(aString);
    if (local != null)
    {
        local.Set(null);
        return;
    }
    // FIXME: or should local variables be protected as well?
    Check(!IsProtected(aString), LispError.KLispErrSymbolProtected);
    iGlobals.remove(aString);
  }

  void PushLocalFrame(boolean aFenced)
  {
    if (aFenced)
    {
        LocalVariableFrame newFrame =
            new LocalVariableFrame(iLocalsList, null);
        iLocalsList = newFrame;
    }
    else
    {
        LocalVariableFrame newFrame =
            new LocalVariableFrame(iLocalsList, iLocalsList.iFirst);
        iLocalsList = newFrame;
    }
  }

  void PopLocalFrame() throws Exception
  {
    LispError.LISPASSERT(iLocalsList != null);
    LocalVariableFrame nextFrame = iLocalsList.iNext;
    iLocalsList.Delete();
    iLocalsList = nextFrame;
  }

  void NewLocal(String aVariable,LispObject aValue) throws Exception
  {
    LispError.LISPASSERT(iLocalsList != null);
    iLocalsList.Add(new LispLocalVariable(aVariable, aValue));
  }

  /// Whether a variable is declared in the current frame itself, rather than
  /// in one of the frames that it can see.
  boolean IsInCurrentFrame(String aVariable)
  {
    for (LispLocalVariable t = iLocalsList.iFirst; t != iLocalsList.iLast; t = t.iNext)
      if (aVariable.equals(t.iVariable))
        return true;
    return false;
  }

  /// Declares the global variables which occur in aExpression as local ones
  /// without a value, so that they stand for themselves in the current frame.
  /// Lazy variables, like I and %, are left out.
  void HideGlobals(LispObject aExpression) throws Exception
  {
    // The lists which are still to be searched. There is no recursion, because
    // expressions can be nested deeply.
    ArrayDeque<LispPtr> lists = new ArrayDeque<>();
    HideGlobal(aExpression, lists);
    while (!lists.isEmpty())
    {
      for (LispObject object = lists.pop().Get(); object != null; object = object.Next().Get())
        HideGlobal(object, lists);
    }
  }

  private void HideGlobal(LispObject aObject, ArrayDeque<LispPtr> aLists) throws Exception
  {
    if (aObject.SubList() != null)
    {
      aLists.push(aObject.SubList());
      return;
    }
    if (aObject.Number(iPrecision) != null || aObject.String() == null)
      return;

    String name = aObject.String();
    LispGlobalVariable global = iGlobals.get(name);
    if (global != null && !global.iLazy && !IsInCurrentFrame(name))
      NewLocal(name, null);
  }


  class LispLocalVariable
  {
    public LispLocalVariable(String aVariable, LispObject aValue)
    {
      iNext = null;
      iVariable = aVariable;
      iValue.Set(aValue);

    }
    LispLocalVariable iNext;
    String iVariable;
    LispPtr iValue = new LispPtr();
  }
  class LocalVariableFrame
  {

      public LocalVariableFrame(LocalVariableFrame aNext, LispLocalVariable aFirst)
      {
        iNext = aNext;
        iFirst = aFirst;
        iLast = aFirst;
      }
      void Add(LispLocalVariable aNew)
      {
          aNew.iNext = iFirst;
          iFirst = aNew;
      }
      void Delete()
      {
        LispLocalVariable t = iFirst;
        LispLocalVariable next;
        while (t != iLast)
        {
          next = t.iNext;
          t = next;
        }
      }


      LocalVariableFrame iNext;
      LispLocalVariable iFirst;
      LispLocalVariable iLast;
  }
  LocalVariableFrame iLocalsList;

  HashMap<String, LispGlobalVariable> iGlobals = new HashMap<>();

  boolean iSecure = false;

  int iLastUniqueId = 1;
  public int GetUniqueId()
  {
    return iLastUniqueId++;
  }

  Writer iCurrentOutput = null;
  Writer iInitialOutput = null;
  // the last character printed there, while another output is in use
  char iInitialOutputLastChar = 0;

  LispPrinter iCurrentPrinter = null;
  LispInput   iCurrentInput   = null;
  InputStatus iInputStatus    = new InputStatus();
  LispTokenizer iCurrentTokenizer;
  LispTokenizer iDefaultTokenizer = new LispTokenizer();
  LispTokenizer iXmlTokenizer = new XmlTokenizer();

  HashMap<String, LispMultiUserFunction> iUserFunctions = new HashMap<>();

  String iError = null;

  public void HoldArgument(String  aOperator, String aVariable) throws Exception
  {
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);
    LispError.Check(multiUserFunc != null,LispError.KLispErrInvalidArg);
    multiUserFunc.HoldArgument(aVariable);
  }

  /// Declare that the argument aVariable of aOperator is a variable which the
  /// function binds.
  public void BindArgument(String aOperator, String aVariable) throws Exception
  {
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);
    LispError.Check(multiUserFunc != null,LispError.KLispErrInvalidArg);
    multiUserFunc.BindArgument(aVariable);
  }
  public void Retract(String aOperator,int aArity) throws Exception
  {
    Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);
    if (multiUserFunc != null)
    {
      multiUserFunc.DeleteBase(aArity);
    }
  }



  public LispUserFunction UserFunction(LispPtr aArguments) throws Exception
  {
    LispMultiUserFunction multiUserFunc =
        iUserFunctions.get(aArguments.Get().String());
    if (multiUserFunc != null)
    {
      int arity = LispStandard.InternalListLength(aArguments)-1;
      return  multiUserFunc.UserFunc(arity);
    }
    return null;
  }

  public LispUserFunction UserFunction(String aName,int aArity) throws Exception
  {
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aName);
    if (multiUserFunc != null)
    {
        return  multiUserFunc.UserFunc(aArity);
    }
    return null;
  }

  public void UnFenceRule(String aOperator,int aArity) throws Exception
  {
    Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);

    LispError.Check(multiUserFunc != null, LispError.KLispErrInvalidArg);
    LispUserFunction userFunc = multiUserFunc.UserFunc(aArity);
    LispError.Check(userFunc != null, LispError.KLispErrInvalidArg);
    userFunc.UnFence();
  }

  public LispMultiUserFunction MultiUserFunction(String aOperator) throws Exception
  {
    // Find existing multiuser func.
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);

    // If none exists, add one to the user functions list
    if (multiUserFunc == null)
    {
        multiUserFunc = new LispMultiUserFunction();
        iUserFunctions.put(aOperator, multiUserFunc);
    }
    return multiUserFunc;
  }


  /// Declare a function whose parameters aren't local variables, because all its
  /// rules are patterns and only use the variables of these. The parameters are
  /// called arg1, arg2, ... for HoldArgument() and BindArgument().
  public void DeclareRuleBase(String aOperator, int aArity) throws Exception
  {
    Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);

    LispPtr parameters = new LispPtr();
    for (int i = aArity; i > 0; i--)
    {
      LispObject parameter = LispAtom.New(this, "arg" + i);
      parameter.Next().Set(parameters.Get());
      parameters.Set(parameter);
    }

    MultiUserFunction(aOperator).DefineRuleBase(new BranchingUserFunction(parameters, false));
  }

  public void DeclareRuleBase(String aOperator, LispPtr aParameters, boolean aListed) throws Exception
  {
    Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);

    LispMultiUserFunction multiUserFunc = MultiUserFunction(aOperator);

    // add an operator with this arity to the multiuserfunc.
    BranchingUserFunction newFunc;
    if (aListed)
    {
        newFunc = new ListedBranchingUserFunction(aParameters);
    }
    else
    {
        newFunc = new BranchingUserFunction(aParameters);
    }
    multiUserFunc.DefineRuleBase(newFunc);
  }

  public void DefineRule(String aOperator,int aArity,
                                  int aPrecedence, LispPtr aPredicate,
                                  LispPtr aBody) throws Exception
  {
    Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);

    // Find existing multiuser func.
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);
    LispError.Check(multiUserFunc != null, LispError.KLispErrCreatingRule);

    // Get the specific user function with the right arity
    LispUserFunction userFunc = multiUserFunc.UserFunc(aArity);
    LispError.Check(userFunc != null, LispError.KLispErrCreatingRule);

    // Declare a new evaluation rule


    if (LispStandard.IsTrue(this, aPredicate))
    {
//        printf("FastPredicate on %s\n",aOperator->String());
        userFunc.DeclareRule(aPrecedence, aBody);
    }
    else
        userFunc.DeclareRule(aPrecedence, aPredicate,aBody);
  }

  void DeclareMacroRuleBase(String aOperator, LispPtr aParameters, boolean aListed) throws Exception
  {
    Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);

    LispMultiUserFunction multiUserFunc = MultiUserFunction(aOperator);
    MacroUserFunction newFunc;
    if (aListed)
    {
      newFunc = new ListedMacroUserFunction(aParameters);
    }
    else
    {
      newFunc = new MacroUserFunction(aParameters);
    }
    multiUserFunc.DefineRuleBase(newFunc);
  }

  void DefineRulePattern(String aOperator,int aArity, int aPrecedence, LispPtr aPredicate, LispPtr aBody) throws Exception
  {
    // Check(!IsProtected(aOperator), LispError.KLispErrSymbolProtected);

    // Find existing multiuser func.
    LispMultiUserFunction multiUserFunc = iUserFunctions.get(aOperator);
    LispError.Check(multiUserFunc != null, LispError.KLispErrCreatingRule);

    // Get the specific user function with the right arity
    LispUserFunction userFunc = multiUserFunc.UserFunc(aArity);
    LispError.Check(userFunc != null, LispError.KLispErrCreatingRule);

    // Declare a new evaluation rule
    userFunc.DeclarePattern(aPrecedence, aPredicate,aBody);
  }


  void Protect(String symbol)
  {
      protected_symbols.add(symbol);
  }

  void UnProtect(String symbol)
  {
      protected_symbols.remove(symbol);
  }

  boolean IsProtected(String symbol)
  {
      return protected_symbols.contains(symbol);
  }

  LispDefFiles iDefFiles = new LispDefFiles();
  InputDirectories iInputDirectories = new InputDirectories();

  String iPrettyReader = null;
  String iPrettyPrinter = null;

}
