
#include "yacas/lispeval.h"
#include "yacas/lispuserfunc.h"
#include "yacas/standard.h"

#include "yacas/errors.h"
#include "yacas/infixparser.h"
#include "yacas/lispio.h"
#include "yacas/platfileio.h"
#include "yacas/stackguard.h"

#include <exception>
#include <regex>
#include <sstream>

LispUserFunction* GetUserFunction(LispEnvironment& aEnvironment,
                                  LispPtr* subList)
{
    LispObject* head = (*subList);
    LispUserFunction* userFunc = aEnvironment.UserFunction(*subList);
    if (userFunc) {
        return userFunc;
    } else if (head->String() != nullptr) {
        LispMultiUserFunction* multiUserFunc =
            aEnvironment.MultiUserFunction(head->String());
        if (multiUserFunc->iFileToOpen != nullptr) {
            LispDefFile* def = multiUserFunc->iFileToOpen;
            multiUserFunc->iFileToOpen = nullptr;
            InternalUse(aEnvironment, def->FileName());
        }
        userFunc = aEnvironment.UserFunction(*subList);
    }
    return userFunc;
}

UserStackInformation& LispEvaluatorBase::StackInformation()
{
    return iBasicInfo;
}

void LispEvaluatorBase::ResetStack() {}

void LispEvaluatorBase::ShowStack(LispEnvironment& aEnvironment,
                                  std::ostream& aOutput)
{
}

// Eval: evaluates an expression. The result of this operation must
// be a unique (copied) element! Eg. its Nixed might be set...
namespace {
    // Counts one level of evaluation depth for as long as it lives, so the
    // depth is restored also when an error propagates out of Eval() (and is
    // caught by TrapError, for instance).
    class EvalDepthGuard {
    public:
        explicit EvalDepthGuard(LispEnvironment& aEnvironment) :
            iEnvironment(aEnvironment)
        {
            ++iEnvironment.iEvalDepth;
        }
        ~EvalDepthGuard() { --iEnvironment.iEvalDepth; }

        EvalDepthGuard(const EvalDepthGuard&) = delete;
        EvalDepthGuard& operator=(const EvalDepthGuard&) = delete;

    private:
        LispEnvironment& iEnvironment;
    };
}

void BasicEvaluator::Eval(LispEnvironment& aEnvironment,
                          LispPtr& aResult,
                          LispPtr& aExpression)
{
    assert(aExpression);

    if (aEnvironment.stop_evaluation) {
        aEnvironment.stop_evaluation = false;
        ShowStack(aEnvironment, aEnvironment.CurrentOutput());
        throw LispErrUserInterrupt();
    }

    const EvalDepthGuard depth(aEnvironment);
    if (aEnvironment.iEvalDepth >= aEnvironment.iMaxEvalDepth) {
        ShowStack(aEnvironment, aEnvironment.CurrentOutput());
        throw LispErrMaxRecurseDepthReached();
    }

    CheckStack();

    const LispString* str = aExpression->String();

    // Evaluate an atom: find the bound value (treat it as a variable)
    if (str) {
        if (str->front() == '\"') {
            aResult = aExpression->Copy();
            return;
        }

        LispPtr val;
        aEnvironment.GetVariable(str, val);
        if (!!val) {
            aResult = (val->Copy());
            return;
        }
        aResult = (aExpression->Copy());
        return;
    }

    {
        LispPtr* subList = aExpression->SubList();

        if (subList) {
            LispObject* head = (*subList);
            if (head) {
                if (head->String()) {
                    {
                        const auto i =
                            aEnvironment.CoreCommands().find(head->String());
                        if (i != aEnvironment.CoreCommands().end()) {
                            i->second.Evaluate(aResult, aEnvironment, *subList);
                            return;
                        }
                    }

                    {
                        LispUserFunction* userFunc;
                        userFunc = GetUserFunction(aEnvironment, subList);
                        if (userFunc) {
                            userFunc->Evaluate(aResult, aEnvironment, *subList);
                            return;
                        }
                    }
                } else {
                    LispPtr oper((*subList));
                    LispPtr args2((*subList)->Nixed());
                    InternalApplyPure(oper, args2, aResult, aEnvironment);
                    return;
                }
                ReturnUnEvaluated(aResult, *subList, aEnvironment);
                return;
            }
        }
        aResult = (aExpression->Copy());
    }
}

void ShowExpression(LispString& outString,
                    LispEnvironment& aEnvironment,
                    LispPtr& aExpression)
{
    InfixPrinter infixprinter(aEnvironment.PreFix(),
                              aEnvironment.InFix(),
                              aEnvironment.PostFix(),
                              aEnvironment.Bodied());
    // Print out the current expression
    std::ostringstream stream;
    infixprinter.Print(aExpression, stream, aEnvironment);
    outString.append(stream.str());

    std::regex_replace(
        outString, std::regex("(^\")|([^\\\\]\")"), std::string("\\\""));
}

static void TraceShowExpression(LispEnvironment& aEnvironment,
                                LispPtr& aExpression)
{
    LispString outString;
    ShowExpression(outString, aEnvironment, aExpression);
    aEnvironment.CurrentOutput().write(outString.c_str(), outString.size());
}

void TraceShowArg(LispEnvironment& aEnvironment,
                  LispPtr& aParam,
                  LispPtr& aValue)
{
    for (int i = 0; i < aEnvironment.iEvalDepth + 2; i++)
        aEnvironment.CurrentOutput().write("  ", 2);
    aEnvironment.CurrentOutput() << "TrArg(\"";
    TraceShowExpression(aEnvironment, aParam);
    aEnvironment.CurrentOutput() << "\",\"";
    TraceShowExpression(aEnvironment, aValue);
    aEnvironment.CurrentOutput() << "\");\n";
}

void TraceShowEnter(LispEnvironment& aEnvironment, LispPtr& aExpression)
{
    for (int i = 0; i < aEnvironment.iEvalDepth; i++)
        aEnvironment.CurrentOutput().write("  ", 2);
    aEnvironment.CurrentOutput() << "TrEnter(\"";
    {
        const char* function = "";
        if (aExpression->SubList()) {
            LispPtr* sub = aExpression->SubList();
            if ((*sub)->String())
                function = (*sub)->String()->c_str();
        }
        aEnvironment.CurrentOutput() << function;
    }
    aEnvironment.CurrentOutput() << "\",\"";
    TraceShowExpression(aEnvironment, aExpression);
    aEnvironment.CurrentOutput() << "\",\"";
    aEnvironment.CurrentOutput() << ""; // file
    aEnvironment.CurrentOutput() << "\",";
    aEnvironment.CurrentOutput() << "0"; // line
    aEnvironment.CurrentOutput() << ");\n";
}

void TraceShowLeave(LispEnvironment& aEnvironment,
                    LispPtr& aResult,
                    LispPtr& aExpression)
{
    for (int i = 0; i < aEnvironment.iEvalDepth; i++)
        aEnvironment.CurrentOutput().write("  ", 2);
    aEnvironment.CurrentOutput().write("TrLeave(\"", 9);
    TraceShowExpression(aEnvironment, aExpression);
    aEnvironment.CurrentOutput().write("\",\"", 3);
    TraceShowExpression(aEnvironment, aResult);
    aEnvironment.CurrentOutput().write("\");\n", 4);
}

void TracedStackEvaluator::PushFrame()
{
    UserStackInformation* op = new UserStackInformation;
    objs.push_back(op);
}

void TracedStackEvaluator::PopFrame()
{
    assert(!objs.empty());
    delete objs.back();
    objs.pop_back();
}

void TracedStackEvaluator::ResetStack()
{
    while (!objs.empty())
        PopFrame();
}

UserStackInformation& TracedStackEvaluator::StackInformation()
{
    return *objs.back();
}

TracedStackEvaluator::~TracedStackEvaluator()
{
    ResetStack();
}

namespace {
    // one line of TraceStack's output: the function, what it does and the
    // expression
    void ShowFrame(LispEnvironment& aEnvironment,
                   const UserStackInformation& aFrame,
                   std::size_t aIndex)
    {
        std::ostream& out = aEnvironment.CurrentOutput();
        out << aIndex << ": ";
        aEnvironment.CurrentPrinter().Print(aFrame.iOperator, out, aEnvironment);

        if (aEnvironment.CoreCommands().contains(aFrame.iOperator->String()))
            out << " (Internal function) ";
        else if (aFrame.iRulePrecedence < 0)
            out << " (User function) ";
        else
            out << " (Rule # " << aFrame.iRulePrecedence
                << (aFrame.iSide ? " in body) " : " in pattern) ");

        if (!!aFrame.iExpression) {
            out << "\n      ";
            const LispPtr* subList = aFrame.iExpression->SubList();
            if (aEnvironment.iEvalDepth > aEnvironment.iMaxEvalDepth - 10 ||
                (!!subList && !!(*subList))) {
                LispString expr;
                LispPtr e(aFrame.iExpression);
                // when the stack has run out, a deeply nested expression
                // can't be printed even with the reserve
                bool printed = true;
                try {
                    PrintExpression(expr, e, aEnvironment, 60);
                } catch (const LispErrStackExhausted&) {
                    printed = false;
                }
                if (printed)
                    out << expr;
                else
                    out << "(nested too deeply to print)";
            }
        }
        out << '\n';
    }
}

void TracedStackEvaluator::ShowStack(LispEnvironment& aEnvironment,
                                     std::ostream& aOutput)
{
    LispLocalEvaluator local(aEnvironment, new BasicEvaluator);

    // the last frames only: the stack can be tens of thousands deep
    const std::size_t upto = objs.size();
    const std::size_t shown = 40;
    const std::size_t from = upto > shown ? upto - shown : 0;
    if (from > 0)
        aEnvironment.CurrentOutput() << "(" << from << " frames before)\n";

    for (std::size_t i = from; i < upto; ++i)
        ShowFrame(aEnvironment, *objs[i], i);
}

void TracedStackEvaluator::Eval(LispEnvironment& aEnvironment,
                                LispPtr& aResult,
                                LispPtr& aExpression)
{
    if (aEnvironment.iEvalDepth >= aEnvironment.iMaxEvalDepth) {
        ShowStack(aEnvironment, aEnvironment.CurrentOutput());
        throw LispErrMaxRecurseDepthReached();
    }

    // Pops the frame when Eval is left, by an error too. A catch that
    // rethrows would not do: with Microsoft's compiler a catch runs on top of
    // the stack of the throw, which is unwound only when the catch ends, so
    // a rethrow from each of thousands of frames overflows the stack.
    class Frame {
    public:
        explicit Frame(TracedStackEvaluator* aEvaluator) :
            iEvaluator(aEvaluator)
        {
            if (iEvaluator)
                iEvaluator->PushFrame();
        }
        ~Frame()
        {
            if (iEvaluator)
                iEvaluator->PopFrame();
        }

        Frame(const Frame&) = delete;
        Frame& operator=(const Frame&) = delete;

    private:
        TracedStackEvaluator* iEvaluator;
    };

    const LispPtr* subList = aExpression->SubList();
    const LispString* str =
        subList && !!(*subList) ? (*subList)->String() : nullptr;
    const Frame frame(str ? this : nullptr);
    if (str) {
        UserStackInformation& st = StackInformation();
        st.iOperator = LispAtom::New(aEnvironment, *str);
        st.iExpression = aExpression;
    }

    // The stack can run out in the evaluator or in what it calls (the
    // matcher, a comparison, a printer); the innermost frame shows the
    // stack, once, after the catch, where the stack is unwound to this frame.
    std::exception_ptr exhausted;
    try {
        BasicEvaluator::Eval(aEnvironment, aResult, aExpression);
    } catch (const LispErrStackExhausted&) {
        exhausted = std::current_exception();
    }
    if (exhausted) {
        if (!iStackShown) {
            iStackShown = true;
            const stackguard_detail::StackReserve reserve;
            ShowStack(aEnvironment, aEnvironment.CurrentOutput());
        }
        std::rethrow_exception(exhausted);
    }
}

void TracedEvaluator::Eval(LispEnvironment& aEnvironment,
                           LispPtr& aResult,
                           LispPtr& aExpression)
{
    if (!aEnvironment.iDebugger)
        throw LispErrGeneric("Internal error: debugging failing");
    if (aEnvironment.iDebugger->Stopped())
        throw LispErrGeneric("");

REENTER:
    errorOutput.clear();
    errorOutput.str("");

    try {
        aEnvironment.iDebugger->Enter(aEnvironment, aExpression);
    } catch (const LispError& error) {
        HandleError(error, aEnvironment, errorOutput);
    }

    if (aEnvironment.iDebugger->Stopped())
        throw LispErrGeneric("");

    if (!errorOutput.str().empty()) {
        aEnvironment.CurrentOutput() << errorOutput.str();
        goto REENTER;
    }

    errorOutput.clear();
    errorOutput.str("");

    try {
        BasicEvaluator::Eval(aEnvironment, aResult, aExpression);
    } catch (const LispError& error) {
        HandleError(error, aEnvironment, errorOutput);
    }

    if (!errorOutput.str().empty()) {
        aEnvironment.CurrentOutput() << errorOutput.str();
        aEnvironment.iDebugger->Error(aEnvironment);
        goto REENTER;
    }

    if (aEnvironment.iDebugger->Stopped())
        throw LispErrGeneric("");

    aEnvironment.iDebugger->Leave(aEnvironment, aResult, aExpression);
    if (aEnvironment.iDebugger->Stopped())
        throw LispErrGeneric("");
}

void DefaultDebugger::Start() {}

void DefaultDebugger::Finish() {}

void DefaultDebugger::Enter(LispEnvironment& aEnvironment, LispPtr& aExpression)
{
    LispLocalEvaluator local(aEnvironment, new BasicEvaluator);
    iTopExpr = (aExpression->Copy());
    LispPtr result;
    defaultEval.Eval(aEnvironment, result, iEnter);
}

void DefaultDebugger::Leave(LispEnvironment& aEnvironment,
                            LispPtr& aResult,
                            LispPtr& aExpression)
{
    LispLocalEvaluator local(aEnvironment, new BasicEvaluator);
    LispPtr result;
    iTopExpr = (aExpression->Copy());
    iTopResult = (aResult);
    defaultEval.Eval(aEnvironment, result, iLeave);
}

bool DefaultDebugger::Stopped()
{
    return iStopped;
}

void DefaultDebugger::Error(LispEnvironment& aEnvironment)
{
    LispLocalEvaluator local(aEnvironment, new BasicEvaluator);
    LispPtr result;
    defaultEval.Eval(aEnvironment, result, iError);
}
