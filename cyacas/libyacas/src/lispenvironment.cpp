
#include "yacas/lispenvironment.h"
#include "yacas/errors.h"
#include "yacas/lispatom.h"
#include "yacas/lispeval.h"
#include "yacas/lispparser.h"
#include "yacas/lispuserfunc.h"
#include "yacas/mathuserfunc.h"
#include "yacas/standard.h"
#include "yacas/stackguard.h"

// we need this only for digits_to_bits
#include "yacas/numbers.h"

#include <algorithm>

LispEnvironment::LispEnvironment(YacasCoreCommands& aCoreCommands,
                                 LispUserFunctions& aUserFunctions,
                                 LispGlobal& aGlobals,
                                 LispHashTable& aHashTable,
                                 std::ostream& aOutput,
                                 LispPrinter& aPrinter,
                                 LispOperators& aPreFixOperators,
                                 LispOperators& aInFixOperators,
                                 LispOperators& aPostFixOperators,
                                 LispOperators& aBodiedOperators,
                                 LispIdentifiers& protected_symbols,
                                 LispInput* aCurrentInput) :
    iPrecision(10),       // default user precision of 10 decimal digits
    iBinaryPrecision(34), // same as 34 bits
    iInputDirectories(),
    // iCleanup(),
    iEvalDepth(0),
    // Where CheckStack knows the stack, deep enough for sums of thousands of
    // terms; a deeper evaluation needs about 3 MB of stack, and on a smaller
    // stack CheckStack stops it first. A runaway recursion whose arguments
    // grow takes time quadratic in this depth to fail. Elsewhere a
    // depth that a stack of a megabyte allows.
    iMaxEvalDepth(stackguard_detail::supported ? 10000 : 1000),
    iExpansionDepth(0),
    stop_evaluation(false),
    iEvaluator(new BasicEvaluator),
    iInputStatus(),
    secure(false),
    iTrue(),
    iFalse(),
    iEndOfFile(),
    iEndStatement(),
    iProgOpen(),
    iProgClose(),
    iNth(),
    iBracketOpen(),
    iBracketClose(),
    iListOpen(),
    iListClose(),
    iComma(),
    iList(),
    iProg(),
    iLastUniqueId(1),
    iDebugger(nullptr),
    iInitialOutput(&aOutput),
    iCoreCommands(aCoreCommands),
    iUserFunctions(aUserFunctions),
    iHashTable(aHashTable),
    iDefFiles(),
    iPrinter(aPrinter),
    iCurrentOutput(&aOutput),
    iGlobals(aGlobals),
    iPreFixOperators(aPreFixOperators),
    iInFixOperators(aInFixOperators),
    iPostFixOperators(aPostFixOperators),
    iBodiedOperators(aBodiedOperators),
    protected_symbols(protected_symbols),
    iCurrentInput(aCurrentInput),
    iPrettyReader(nullptr),
    iPrettyPrinter(nullptr),
    iDefaultTokenizer(),
    iXmlTokenizer(),
    iCurrentTokenizer(&iDefaultTokenizer)
{
    iTrue = LispAtom::New(*this, "True");
    iFalse = LispAtom::New(*this, "False");

    Protect(iTrue->String());
    Protect(iFalse->String());

    iEndOfFile = LispAtom::New(*this, "EndOfFile");
    iEndStatement = LispAtom::New(*this, ";");
    iProgOpen = LispAtom::New(*this, "[");
    iProgClose = LispAtom::New(*this, "]");
    iNth = LispAtom::New(*this, "Nth");
    iBracketOpen = LispAtom::New(*this, "(");
    iBracketClose = LispAtom::New(*this, ")");
    iListOpen = LispAtom::New(*this, "{");
    iListClose = LispAtom::New(*this, "}");
    iComma = LispAtom::New(*this, ",");
    iList = LispAtom::New(*this, "List");
    iProg = LispAtom::New(*this, "Prog");

    Protect(iList->String());
    Protect(iProg->String());

    Protect(iHashTable.LookUp("Infinity"));
    Protect(iHashTable.LookUp("Undefined"));

    PushLocalFrame(true);
}

LispEnvironment::~LispEnvironment()
{
    // the states may hold expressions and strings of this environment
    iStates.clear();
    delete iEvaluator;
    delete iDebugger;
}

void LispEnvironment::SetPrecision(int aPrecision)
{
    iPrecision = aPrecision; // precision in decimal digits
    iBinaryPrecision = digits_to_bits(aPrecision, BASE10); // in bits
}

int LispEnvironment::GetUniqueId()
{
    return iLastUniqueId++;
}

LispPtr* LispEnvironment::FindLocal(const LispString* aVariable)
{
    assert(!_local_frames.empty());

    std::size_t last = _local_vars.size();

    for (std::vector<LocalVariableFrame>::const_reverse_iterator f =
             _local_frames.rbegin();
         f != _local_frames.rend();
         ++f) {
        const std::size_t first = f->first;
        for (std::size_t i = last; i > first; --i)
            if (_local_vars[i - 1].var == aVariable)
                return &_local_vars[i - 1].val;

        if (f->fenced)
            break;

        last = first;
    }
    return nullptr;
}

bool LispEnvironment::GetLocal(const LispString* aVariable, LispPtr& aValue)
{
    const LispPtr* local = FindLocal(aVariable);
    if (!local)
        return false;

    aValue = *local;
    return true;
}

void LispEnvironment::SetVariable(const LispString* aVariable,
                                  const LispPtr& aValue,
                                  bool aGlobalLazyVariable)
{
    if (LispPtr* local = FindLocal(aVariable)) {
        *local = aValue;
        return;
    }

    // FIXME: or should local variables be protected as well?
    if (Protected(aVariable))
        throw LispErrProtectedSymbol(*aVariable);

    auto i = iGlobals.find(aVariable);
    if (i != iGlobals.end())
        i->second = LispGlobalVariable(aValue);
    else
        i = iGlobals
                .insert(std::make_pair(aVariable, LispGlobalVariable(aValue)))
                .first;

    if (aGlobalLazyVariable)
        i->second.iLazy = true;
}

void LispEnvironment::GetVariable(const LispString* aVariable, LispPtr& aResult)
{
    aResult = nullptr;

    if (LispPtr* local = FindLocal(aVariable)) {
        aResult = *local;
        return;
    }

    auto i = iGlobals.find(aVariable);

    if (i != iGlobals.end()) {
        // what is calculated in numeric mode or from facts holds only there
        const bool keep = !iNumericMode && !iFacts;
        if (i->second.iLazy && (!keep || !i->second.iEvaluated)) {
            // The evaluation can change or clear the variable itself, so the
            // expression has to be kept and the variable looked up again.
            LispPtr expression(i->second.iValue);
            iEvaluator->Eval(*this, aResult, expression);

            // A numeric result depends on the precision, and must not replace
            // the exact one.
            if (!keep)
                return;

            i = iGlobals.find(aVariable);
            if (i != iGlobals.end()) {
                i->second.iValue = aResult;
                i->second.iEvaluated = true;
            }
        } else {
            aResult = i->second.iValue;
        }
    } else if (iNumericMode) {
        GetNumericConstant(aVariable, aResult);
    }
}

void LispEnvironment::SetNumericConstant(const LispString* aName,
                                         const LispPtr& aExpression)
{
    iNumericConstants[aName] = aExpression;
}

void LispEnvironment::GetNumericConstant(const LispString* aName,
                                         LispPtr& aResult)
{
    const auto i = iNumericConstants.find(aName);

    if (i == iNumericConstants.end())
        return;

    // The evaluation can declare constants, so the expression has to be kept.
    LispPtr expression(i->second);
    iEvaluator->Eval(*this, aResult, expression);
}

void LispEnvironment::UnsetVariable(const LispString* var)
{
    if (LispPtr* local = FindLocal(var))
        *local = nullptr;
    else {
        // FIXME: or should local variables be protected as well?
        if (Protected(var))
            throw LispErrProtectedSymbol(*var);
        iGlobals.erase(var);
    }
}

void LispEnvironment::PushLocalFrame(bool fenced)
{
    _local_frames.emplace_back(_local_vars.size(), fenced);
}

void LispEnvironment::PopLocalFrame()
{
    assert(!_local_frames.empty());

    _local_vars.erase(_local_vars.begin() + _local_frames.back().first,
                      _local_vars.end());
    _local_frames.pop_back();
}

void LispEnvironment::NewLocal(const LispString* var, LispObject* val)
{
    assert(!_local_frames.empty());

    _local_vars.emplace_back(var, val);
}

bool LispEnvironment::IsInCurrentFrame(const LispString* aVariable) const
{
    assert(!_local_frames.empty());

    return std::any_of(_local_vars.begin() + _local_frames.back().first,
                       _local_vars.end(),
                       [aVariable](const LispLocalVariable& v) {
                           return v.var == aVariable;
                       });
}

void LispEnvironment::HideGlobals(const LispPtr& aExpression)
{
    // The lists which are still to be searched. There is no recursion, because
    // expressions can be nested deeply.
    std::vector<LispObject*> lists;

    const auto visit = [this, &lists](LispObject* aObject) {
        if (LispPtr* list = aObject->SubList()) {
            lists.push_back(*list);
            return;
        }

        if (aObject->Number(0) || !aObject->String())
            return;

        const LispString* name = aObject->String();
        const auto i = iGlobals.find(name);
        if (i != iGlobals.end() && !i->second.iLazy && !IsInCurrentFrame(name))
            NewLocal(name, nullptr);
    };

    visit(aExpression);
    while (!lists.empty()) {
        LispObject* object = lists.back();
        lists.pop_back();
        for (; object; object = object->Nixed())
            visit(object);
    }
}

void LispEnvironment::CurrentLocals(LispPtr& aResult)
{
    assert(!_local_frames.empty());

    LispObject* locals = nullptr;

    std::size_t last = _local_vars.size();

    for (std::vector<LocalVariableFrame>::const_reverse_iterator f =
             _local_frames.rbegin();
         f != _local_frames.rend();
         ++f) {
        const std::size_t first = f->first;
        for (std::size_t i = last; i > first; --i)
            locals =
                LispObjectAdder(LispAtom::New(*this, *_local_vars[i - 1].var)) +
                LispObjectAdder(locals);

        if (f->fenced)
            break;

        last = first;
    }
    aResult = LispSubList::New(LispObjectAdder(iList->Copy()) +
                               LispObjectAdder(locals));
}

void LispEnvironment::GlobalVariables(LispPtr& aResult)
{
    LispPtr vars(iList->Copy());
    LispIterator tail(vars);
    ++tail;

    for (const auto& p: iGlobals) {
        if (p.first->front() == '$' || p.first->front() == '%')
            continue;
        *tail = LispAtom::New(*this, *p.first);
        ++tail;
    }
    aResult = LispSubList::New(vars);
}

LispPrinter& LispEnvironment::CurrentPrinter()
{
    return iPrinter;
}

LispDefFiles& LispEnvironment::DefFiles()
{
    return iDefFiles;
}

LispOperators& LispEnvironment::PreFix()
{
    return iPreFixOperators;
}
LispOperators& LispEnvironment::InFix()
{
    return iInFixOperators;
}
LispOperators& LispEnvironment::PostFix()
{
    return iPostFixOperators;
}
LispOperators& LispEnvironment::Bodied()
{
    return iBodiedOperators;
}

LispInput* LispEnvironment::CurrentInput()
{
    return iCurrentInput;
}

void LispEnvironment::SetCurrentInput(LispInput* aInput)
{
    iCurrentInput = aInput;
}

std::ostream& LispEnvironment::CurrentOutput()
{
    return *iCurrentOutput;
}

void LispEnvironment::SetCurrentOutput(std::ostream& aOutput)
{
    iCurrentOutput = &aOutput;
}

LispLocalOutput::LispLocalOutput(LispEnvironment& aEnvironment,
                                 std::ostream& aOutput) :
    iEnvironment(aEnvironment),
    iPreviousOutput(&aEnvironment.CurrentOutput()),
    iPreviousLastChar(aEnvironment.CurrentPrinter().LastChar())
{
    const std::ostream* initial = iEnvironment.iInitialOutput;

    if (iPreviousOutput == initial)
        iEnvironment.iInitialOutputLastChar = iPreviousLastChar;

    iEnvironment.SetCurrentOutput(aOutput);

    // ToStdout() in ToString() goes on where the initial output has stopped
    iEnvironment.CurrentPrinter().RememberLastChar(
        &aOutput == initial ? iEnvironment.iInitialOutputLastChar : 0);
}

LispLocalOutput::~LispLocalOutput()
{
    const std::ostream* initial = iEnvironment.iInitialOutput;

    if (&iEnvironment.CurrentOutput() == initial)
        iEnvironment.iInitialOutputLastChar =
            iEnvironment.CurrentPrinter().LastChar();

    iEnvironment.SetCurrentOutput(*iPreviousOutput);

    iEnvironment.CurrentPrinter().RememberLastChar(
        iPreviousOutput == initial ? iEnvironment.iInitialOutputLastChar
                                   : iPreviousLastChar);
}

LispUserFunction* LispEnvironment::UserFunction(LispPtr& aArguments)
{
    auto i = iUserFunctions.find(aArguments->String());
    if (i != iUserFunctions.end()) {
        LispMultiUserFunction* multiUserFunc = &i->second;
        int arity = InternalListLength(aArguments) - 1;
        return multiUserFunc->UserFunc(arity);
    }
    return nullptr;
}

LispUserFunction* LispEnvironment::UserFunction(const LispString* aName,
                                                int aArity)
{
    auto i = iUserFunctions.find(aName);
    if (i != iUserFunctions.end())
        return i->second.UserFunc(aArity);

    return nullptr;
}

void LispEnvironment::UnFenceRule(const LispString* aOperator, int aArity)
{
    if (Protected(aOperator))
        throw LispErrProtectedSymbol(*aOperator);

    auto i = iUserFunctions.find(aOperator);

    if (i == iUserFunctions.end())
        throw LispErrInvalidArg();

    LispMultiUserFunction* multiUserFunc = &i->second;

    LispUserFunction* userFunc = multiUserFunc->UserFunc(aArity);

    if (!userFunc)
        throw LispErrInvalidArg();

    userFunc->UnFence();
}

void LispEnvironment::Retract(const LispString* aOperator, int aArity)
{
    if (Protected(aOperator))
        throw LispErrProtectedSymbol(*aOperator);

    auto i = iUserFunctions.find(aOperator);

    if (i != iUserFunctions.end())
        i->second.DeleteBase(aArity);
}

void LispEnvironment::DeclareRuleBase(const LispString* aOperator, int aArity)
{
    if (Protected(aOperator))
        throw LispErrProtectedSymbol(*aOperator);

    LispPtr parameters;
    for (int i = aArity; i > 0; --i) {
        LispPtr p(LispAtom::New(*this, "arg" + std::to_string(i)));
        p->Nixed() = parameters;
        parameters = p;
    }

    MultiUserFunction(aOperator)->DefineRuleBase(
        new BranchingUserFunction(parameters, false));
}

void LispEnvironment::DeclareRuleBase(const LispString* aOperator,
                                      LispPtr& aParameters,
                                      int aListed)
{
    if (Protected(aOperator))
        throw LispErrProtectedSymbol(*aOperator);

    LispMultiUserFunction* multiUserFunc = MultiUserFunction(aOperator);

    /*
     if (multiUserFunc->iFileToOpen)
    {
        LISPASSERT(multiUserFunc->iFileToOpen->iIsLoaded);
        }
        */

    // add an operator with this arity to the multiuserfunc.
    BranchingUserFunction* newFunc =
        aListed ? new ListedBranchingUserFunction(aParameters)
                : new BranchingUserFunction(aParameters);

    multiUserFunc->DefineRuleBase(newFunc);
}

void LispEnvironment::DeclareMacroRuleBase(const LispString* aOperator,
                                           LispPtr& aParameters,
                                           int aListed)
{
    if (Protected(aOperator))
        throw LispErrProtectedSymbol(*aOperator);

    LispMultiUserFunction* multiUserFunc = MultiUserFunction(aOperator);

    MacroUserFunction* newFunc = aListed
                                     ? new ListedMacroUserFunction(aParameters)
                                     : new MacroUserFunction(aParameters);

    multiUserFunc->DefineRuleBase(newFunc);
}

LispMultiUserFunction*
LispEnvironment::MultiUserFunction(const LispString* aOperator)
{
    auto i = iUserFunctions.find(aOperator);

    if (i != iUserFunctions.end())
        return &i->second;

    LispMultiUserFunction newMulti;
    return &iUserFunctions.insert(std::make_pair(aOperator, newMulti))
                .first->second;
}

void LispEnvironment::HoldArgument(const LispString* aOperator,
                                   const LispString* aVariable)
{
    auto i = iUserFunctions.find(aOperator);

    if (i == iUserFunctions.end())
        throw LispErrInvalidArg();

    LispMultiUserFunction* multiUserFunc = &i->second;

    multiUserFunc->HoldArgument(aVariable);
}

void LispEnvironment::BindArgument(const LispString* aOperator,
                                   const LispString* aVariable)
{
    const auto i = iUserFunctions.find(aOperator);

    if (i == iUserFunctions.end())
        throw LispErrInvalidArg();

    i->second.BindArgument(aVariable);
}

void LispEnvironment::SetFacts(const LispPtr& aFacts)
{
    LispPtr* list = aFacts ? aFacts->SubList() : nullptr;
    if (list && (*list)->Nixed())
        iFacts = aFacts;
    else
        iFacts = nullptr;
}

void LispEnvironment::Protect(const LispString* symbol)
{
    protected_symbols.insert(symbol);
}

void LispEnvironment::UnProtect(const LispString* symbol)
{
    protected_symbols.erase(symbol);
}

bool LispEnvironment::Protected(const LispString* symbol) const
{
    return protected_symbols.find(symbol) != protected_symbols.end();
}

void LispEnvironment::DefineRule(const LispString* aOperator,
                                 int aArity,
                                 int aPrecedence,
                                 LispPtr& aPredicate,
                                 LispPtr& aBody)
{
    if (Protected(aOperator))
        throw LispErrProtectedSymbol(*aOperator);

    // Find existing multiuser func.
    auto i = iUserFunctions.find(aOperator);

    if (i == iUserFunctions.end())
        throw LispErrCreatingRule();

    LispMultiUserFunction* multiUserFunc = &i->second;

    // Get the specific user function with the right arity
    LispUserFunction* userFunc = multiUserFunc->UserFunc(aArity);

    if (!userFunc)
        throw LispErrCreatingRule();

    // Declare a new evaluation rule

    if (IsTrue(*this, aPredicate)) {
        //        printf("FastPredicate on %s\n",aOperator->String());
        userFunc->DeclareRule(aPrecedence, aBody);
    } else
        userFunc->DeclareRule(aPrecedence, aPredicate, aBody);
}

void LispEnvironment::DefineRulePattern(const LispString* aOperator,
                                        int aArity,
                                        int aPrecedence,
                                        LispPtr& aPredicate,
                                        LispPtr& aBody)
{
    //    if (Protected(aOperator))
    //        throw LispErrProtectedSymbol(*aOperator);

    // Find existing multiuser func.
    auto i = iUserFunctions.find(aOperator);

    if (i == iUserFunctions.end())
        throw LispErrCreatingRule();

    LispMultiUserFunction* multiUserFunc = &i->second;

    // Get the specific user function with the right arity
    LispUserFunction* userFunc = multiUserFunc->UserFunc(aArity);

    if (!userFunc)
        throw LispErrCreatingRule();

    // Declare a new evaluation rule
    userFunc->DeclarePattern(aPrecedence, aPredicate, aBody);
}

void LispEnvironment::SetCommand(YacasEvalCaller aEvaluatorFunc,
                                 const char* aString,
                                 int aNrArgs,
                                 int aFlags)
{
    const LispString* name = HashTable().LookUp(aString);
    YacasEvaluator eval(aEvaluatorFunc, aNrArgs, aFlags);
    auto i = iCoreCommands.find(name);
    if (i != iCoreCommands.end())
        i->second = eval;
    else
        iCoreCommands.insert(std::make_pair(name, eval));
}

void LispEnvironment::RemoveCoreCommand(char* aString)
{
    iCoreCommands.erase(HashTable().LookUp(aString));
}

LispLocalEvaluator::LispLocalEvaluator(LispEnvironment& aEnvironment,
                                       LispEvaluatorBase* aNewEvaluator) :
    iPreviousEvaluator(aEnvironment.iEvaluator),
    iEnvironment(aEnvironment)
{
    aEnvironment.iEvaluator = aNewEvaluator;
}
LispLocalEvaluator::~LispLocalEvaluator()
{
    delete iEnvironment.iEvaluator;
    iEnvironment.iEvaluator = iPreviousEvaluator;
}

LispLocalTrace::LispLocalTrace(LispUserFunction* aUserFunc) :
    iUserFunc(aUserFunc)
{
    if (iUserFunc != nullptr)
        iUserFunc->Trace();
}
LispLocalTrace::~LispLocalTrace()
{
    if (iUserFunc != nullptr)
        iUserFunc->UnTrace();
}
