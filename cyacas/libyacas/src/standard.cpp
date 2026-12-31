// \file standard.cpp
// Implementation of some standard lisp operations
//
#include "yacas/standard.h"
#include "yacas/lispatom.h"
#include "yacas/lispenvironment.h"
#include "yacas/lisperror.h"

#include "yacas/infixparser.h"
#include "yacas/lispenvironment.h"
#include "yacas/lispeval.h"
#include "yacas/lispio.h"
#include "yacas/numbers.h"
#include "yacas/platfileio.h"
#include "yacas/stackguard.h"
#include "yacas/stringio.h"
#include "yacas/tokenizer.h"

#include <charconv>
#include <sstream>

bool InternalIsList(const LispEnvironment& env, const LispPtr& aPtr)
{
    if (!aPtr)
        return false;
    if (!aPtr->SubList())
        return false;
    if (!(*aPtr->SubList()))
        return false;
    if ((*aPtr->SubList())->String() != env.iList->String())
        return false;
    return true;
}

bool InternalIsString(const LispString* aOriginal)
{
    return aOriginal && aOriginal->length() > 1 && aOriginal->front() == '\"' &&
           aOriginal->back() == '\"';
}

/* TODO: in documenting the choices made in the C++ engine, perhaps document why
   I pass objects that should contain the result by reference. Result string
   passed in by reference to avoid copy-constructors etcetera (allowing the code
   to share the same LispString in different places).
 */
std::string InternalUnstringify(const std::string& s)
{
    /*TODO: should these not be checked also higher up, and should this not be
     * an assert at this level? ideally this function should be as efficient as
     * possible (allowing for a code generator to generate compiled code that
     * calls this function immediately. The compiler could prove that the input
     * is valid, so the checks would not be needed here in a non-debug run).
     *
     * Also do not forget to make the change in the Java version then, and find
     * the other places where this is relevant.
     */
    if (s.size() < 2 || s.front() != '\"' || s.back() != '\"')
        throw LispErrInvalidArg();

    return std::string(s.c_str() + 1, s.size() - 2);
}

int InternalAsciiToInt(const LispString& aString)
{
    // An optional sign followed by decimal digits, and nothing else; checked
    // and converted in one pass. std::from_chars accepts '-' but not '+'.
    const char* first = aString.data();
    const char* const last = first + aString.size();

    if (first != last && *first == '+') {
        ++first;
        if (first == last || *first == '-')
            throw LispErrInvalidArg();
    }

    int value;
    const auto [ptr, ec] = std::from_chars(first, last, value);

    // not an integer, trailing characters, or outside the range of int
    if (ec != std::errc() || ptr != last)
        throw LispErrInvalidArg();

    return value;
}

bool IsNumber(const std::string& s, bool aAllowFloat)
{
    const char* ptr = s.c_str();

    if (*ptr == '-' || *ptr == '+')
        ptr++;

    int nrDigits = 0;
    int index = 0;
    while (std::isdigit(ptr[index])) {
        nrDigits++;
        index++;
    }

    if (ptr[index] == '.') {
        if (!aAllowFloat)
            return false;
        index++;
        while (std::isdigit(ptr[index])) {
            nrDigits++;
            index++;
        }
    }
    if (nrDigits == 0)
        return false;
    if (ptr[index] == 'e' || ptr[index] == 'E') {
        if (!aAllowFloat)
            return false;
        index++;
        if (ptr[index] == '-' || ptr[index] == '+')
            index++;
        while (ptr[index] >= '0' && ptr[index] <= '9')
            index++;
    }
    if (ptr[index] != '\0')
        return false;
    return true;
}

void InternalNth(LispPtr& aResult, const LispPtr& aArg, int n)
{
    if (n < 0 || !aArg || !aArg->SubList())
        throw LispErrInvalidArg();

    LispIterator iter(*aArg->SubList());

    while (n > 0) {
        if (!iter.getObj())
            throw LispErrInvalidArg();

        ++iter;
        n--;
    }

    if (!iter.getObj())
        throw LispErrInvalidArg();

    aResult = (iter.getObj()->Copy());
}

void InternalTail(LispPtr& aResult, const LispPtr& aArg)
{
    if (!aArg)
        throw LispErrInvalidArg();

    LispPtr* iter = aArg->SubList();

    if (!iter || !*iter)
        throw LispErrInvalidArg();

    aResult = (LispSubList::New((*iter)->Nixed()));
}

void InternalReverseList(LispPtr& aResult, const LispPtr& aOriginal)
{
    LispPtr iter(aOriginal);
    LispPtr previous;
    LispPtr tail(aOriginal);

    while (!!iter) {
        tail = iter->Nixed();
        iter->Nixed() = (previous);
        previous = iter;
        iter = tail;
    }
    aResult = previous;
}

void InternalFlatCopy(LispPtr& aResult, const LispPtr& aOriginal)
{
    LispConstIterator orig(aOriginal);
    LispIterator res(aResult);

    while (orig.getObj()) {
        (*res) = (orig.getObj()->Copy());
        ++orig;
        ++res;
    }
}

std::size_t InternalListLength(const LispPtr& aOriginal)
{
    LispConstIterator iter(aOriginal);
    std::size_t length = 0;
    while (iter.getObj()) {
        ++iter;
        length++;
    }
    return length;
}

static bool ExpressionsEqual(const LispEnvironment& aEnvironment,
                             const LispPtr& aExpression1,
                             const LispPtr& aExpression2,
                             bool aExact);

bool InternalStrictTotalOrder(const LispEnvironment& env,
                              const LispPtr& e1,
                              const LispPtr& e2)
{
    if (e1.ptr() == e2.ptr())
        return false;

    if (!e1.ptr() && e2.ptr())
        return true;

    if (e1.ptr() && !e2.ptr())
        return false;

    const BigNumber* n1 = e1->Number(env.Precision());
    const BigNumber* n2 = e2->Number(env.Precision());

    if (n1 && !n2)
        return true;

    if (!n1 && n2)
        return false;

    if (n1 && n2) {
        if (n1->LessThan(*n2))
            return true;

        // Equal numbers may differ by rounding errors, so the numbers which are
        // equal to a given one don't have to be equal to each other. An order
        // needs the exact values.
        if (n2->LessThan(*n1))
            return false;

        return InternalStrictTotalOrder(env, e1->Nixed(), e2->Nixed());
    }

    const LispString* s1 = e1->String();
    const LispString* s2 = e2->String();

    if (s1 && !s2)
        return true;

    if (!s1 && s2)
        return false;

    if (s1 && s2) {
        const int c = s1->compare(*s2);

        if (c)
            return c < 0;

        return InternalStrictTotalOrder(env, e1->Nixed(), e2->Nixed());
    }

    LispPtr* l1 = e1->SubList();
    LispPtr* l2 = e2->SubList();

    if (!l1 && l2)
        return true;

    if (l1 && !l2)
        return false;

    if (l1 && l2) {
        CheckStack();

        LispIterator i1(*l1);
        LispIterator i2(*l2);

        while (i1.getObj() && i2.getObj()) {
            const LispPtr& p1 = *i1;
            const LispPtr& p2 = *i2;

            if (ExpressionsEqual(env, p1, p2, true)) {
                ++i1;
                ++i2;

                continue;
            }

            return InternalStrictTotalOrder(env, p1, p2);
        }

        if (i1.getObj())
            return false;

        if (i2.getObj())
            return true;

        return false;
    }

    const GenericClass* g1 = e1->Generic();
    const GenericClass* g2 = e2->Generic();

    return g1 && g2 && g1->Number() < g2->Number();
}

bool InternalEquals(const LispEnvironment& aEnvironment,
                    const LispPtr& aExpression1,
                    const LispPtr& aExpression2)
{
    return ExpressionsEqual(aEnvironment, aExpression1, aExpression2, false);
}

static bool NumbersEqual(const BigNumber* n1, const BigNumber* n2, bool aExact)
{
    if (n1 == n2)
        return true;

    if (!n1 || !n2)
        return false;

    if (aExact)
        return !n1->LessThan(*n2) && !n2->LessThan(*n1);

    return n1->Equals(*n2);
}

// Numbers are compared to their precision, or exactly if aExact is true
static bool ExpressionsEqual(const LispEnvironment& aEnvironment,
                             const LispPtr& aExpression1,
                             const LispPtr& aExpression2,
                             bool aExact)
{
    // Handle pointers to same, or nullptr
    if (aExpression1.ptr() ==
        aExpression2.ptr()) // compare pointers to LispObject
        return true;

    if (!aExpression1.ptr() || !aExpression2.ptr())
        return false;

    const BigNumber* n1 = aExpression1->Number(aEnvironment.Precision());
    const BigNumber* n2 = aExpression2->Number(aEnvironment.Precision());
    if (n1 || n2)
        return NumbersEqual(n1, n2, aExact);

    // Pointers to strings should be the same
    if (aExpression1->String() != aExpression2->String()) {
        return false;
    }

    // Handle same sublists, or nullptr. Generic objects can be changed, so each
    // of them is equal only to itself.
    if (aExpression1->SubList() == aExpression2->SubList()) {
        return aExpression1->Generic() == aExpression2->Generic();
    }

    // Now check the sublists
    if (aExpression1->SubList()) {
        if (!aExpression2->SubList()) {
            return false;
        }

        CheckStack();

        LispIterator iter1(*aExpression1->SubList());
        LispIterator iter2(*aExpression2->SubList());

        while (iter1.getObj() && iter2.getObj()) {
            // compare two list elements
            if (!ExpressionsEqual(aEnvironment, *iter1, *iter2, aExact)) {
                return false;
            }

            // Step to next
            ++iter1;
            ++iter2;
        }
        // Lists don't have the same length
        if (iter1.getObj() != iter2.getObj())
            return false;

        // Same!
        return true;
    }

    // expressions sublists are not the same!
    return false;
}

void DoInternalLoad(LispEnvironment& aEnvironment, LispInput* aInput)
{
    LispLocalInput localInput(aEnvironment, aInput);

    // TODO make "EndOfFile" a global thing
    // read-parse-eval to the end of file
    const LispString* eof = aEnvironment.HashTable().LookUp("EndOfFile");
    bool endoffile = false;

    LispTokenizer tok;
    InfixParser parser(tok,
                       *aEnvironment.CurrentInput(),
                       aEnvironment,
                       aEnvironment.PreFix(),
                       aEnvironment.InFix(),
                       aEnvironment.PostFix(),
                       aEnvironment.Bodied());

    while (!endoffile) {
        LispPtr readIn;
        // Read expression
        parser.Parse(readIn);

        if (!readIn)
            throw LispErrReadingFile();

        // Check for end of file
        if (readIn->String() == eof) {
            endoffile = true;
        }
        // Else evaluate
        else {
            LispPtr result;
            aEnvironment.iEvaluator->Eval(aEnvironment, result, readIn);
        }
    }
}

void InternalLoad(LispEnvironment& aEnvironment, const std::string& aFileName)
{
    const std::string oper = InternalUnstringify(aFileName);

    InputStatus oldstatus = aEnvironment.iInputStatus;
    aEnvironment.iInputStatus.SetTo(oper);

    // TODO make the file api platform independent!!!!
    // Open file
    LispLocalFile localFP(
        aEnvironment, oper, true, aEnvironment.iInputDirectories);

    if (!localFP.stream.is_open())
        throw LispErrFileNotFound();

    StdFileInput newInput(localFP, aEnvironment.iInputStatus);
    DoInternalLoad(aEnvironment, &newInput);

    aEnvironment.iInputStatus.RestoreFrom(oldstatus);
}

void InternalUse(LispEnvironment& aEnvironment, const std::string& aFileName)
{
    LispDefFile* def = aEnvironment.DefFiles().File(aFileName);
    if (!def->IsLoaded()) {
        def->SetLoaded();

        for (const LispString* s : def->symbols)
            aEnvironment.UnProtect(s);

        InternalLoad(aEnvironment, aFileName);

        for (const LispString* s : def->symbols)
            aEnvironment.Protect(s);
    }
}

void InternalApplyValues(LispEnvironment& aEnvironment,
                         LispPtr& aResult,
                         const LispString* aOperator,
                         LispPtr& aArgs)
{
    if (!InternalIsString(aOperator))
        throw LispErrNotString();

    const LispString* name = SymbolName(aEnvironment, *aOperator);

    LispPtr call(LispAtom::New(aEnvironment, *name));
    call->Nixed() = aArgs;

    // If the function isn't defined, all the arguments are evaluated.
    const EvalFuncBase* function = nullptr;
    const auto core = aEnvironment.CoreCommands().find(call->String());
    if (core != aEnvironment.CoreCommands().end())
        function = &core->second;
    else
        function = GetUserFunction(aEnvironment, &call);

    LispObject* last = call;
    std::size_t index = 0;
    for (LispIterator iter(aArgs); iter.getObj(); ++iter, ++index) {
        LispObject* argument = iter.getObj()->Copy();
        if (!function || !function->HoldsArgument(index)) {
            LispPtr hold(LispAtom::New(aEnvironment, "Hold"));
            hold->Nixed() = argument;
            argument = LispSubList::New(hold);
        }
        last->Nixed() = argument;
        last = argument;
    }

    LispPtr body(LispSubList::New(call));
    aEnvironment.iEvaluator->Eval(aEnvironment, aResult, body);
}

void InternalApplyString(LispEnvironment& aEnvironment,
                         LispPtr& aResult,
                         const LispString* aOperator,
                         LispPtr& aArgs)
{
    if (!InternalIsString(aOperator))
        throw LispErrNotString();

    LispObject* head =
        LispAtom::New(aEnvironment, *SymbolName(aEnvironment, *aOperator));
    head->Nixed() = (aArgs);
    LispPtr body(LispSubList::New(head));
    aEnvironment.iEvaluator->Eval(aEnvironment, aResult, body);
}

void InternalApplyPure(LispPtr& oper,
                       LispPtr& args2,
                       LispPtr& aResult,
                       LispEnvironment& aEnvironment)
{
    LispPtr* chk1 = oper->SubList();

    if (!chk1)
        throw LispErrInvalidArg();

    LispPtr oper2((*chk1)->Nixed());

    if (!oper2)
        throw LispErrInvalidArg();

    LispPtr body(oper2->Nixed());

    if (!body)
        throw LispErrInvalidArg();

    LispPtr* chk2 = oper2->SubList();

    if (!chk2 || !*chk2)
        throw LispErrInvalidArg();

    oper2 = ((*chk2)->Nixed());

    LispLocalFrame frame(aEnvironment, false);

    while (!!oper2) {
        if (!args2)
            throw LispErrInvalidArg();

        const LispString* var = oper2->String();

        if (!var)
            throw LispErrInvalidArg();

        LispPtr newly(args2->Copy());

        aEnvironment.NewLocal(var, newly);

        oper2 = (oper2->Nixed());

        args2 = (args2->Nixed());
    }

    if (args2)
        throw LispErrInvalidArg();

    aEnvironment.iEvaluator->Eval(aEnvironment, aResult, body);
}

void InternalEvalString(LispEnvironment& aEnvironment,
                        LispPtr& aResult,
                        const char* aString)
{
    LispString full(aString);
    full.push_back(';');
    StringInput input(full, aEnvironment.iInputStatus);
    LispPtr lispexpr;
    LispTokenizer& tok = *aEnvironment.iCurrentTokenizer;
    InfixParser parser(tok,
                       input,
                       aEnvironment,
                       aEnvironment.PreFix(),
                       aEnvironment.InFix(),
                       aEnvironment.PostFix(),
                       aEnvironment.Bodied());
    parser.Parse(lispexpr);

    aEnvironment.iEvaluator->Eval(aEnvironment, aResult, lispexpr);
}

LispObject* operator+(const LispObjectAdder& left, const LispObjectAdder& right)
{
    LispObject* trav = left.iPtr;
    while (!!trav->Nixed()) {
        trav = trav->Nixed();
    }
    trav->Nixed() = (right.iPtr);
    return left.iPtr;
}

void ParseExpression(LispPtr& aResult,
                     const char* aString,
                     LispEnvironment& aEnvironment)
{
    LispString full(aString);
    full.push_back(';');
    StringInput input(full, aEnvironment.iInputStatus);
    aEnvironment.iInputStatus.SetTo("String");
    LispTokenizer& tok = *aEnvironment.iCurrentTokenizer;
    InfixParser parser(tok,
                       input,
                       aEnvironment,
                       aEnvironment.PreFix(),
                       aEnvironment.InFix(),
                       aEnvironment.PostFix(),
                       aEnvironment.Bodied());
    parser.Parse(aResult);
}

void ReturnUnEvaluated(LispPtr& aResult,
                       LispPtr& aArguments,
                       LispEnvironment& aEnvironment)
{
    LispPtr full(aArguments->Copy());
    aResult = (LispSubList::New(full));

    LispIterator iter(aArguments);
    ++iter;

    while (iter.getObj()) {
        LispPtr next;
        aEnvironment.iEvaluator->Eval(aEnvironment, next, *iter);
        full->Nixed() = (next);
        full = (next);
        ++iter;
    }
    full->Nixed() = (nullptr);
}

void PrintExpression(LispString& aResult,
                     LispPtr& aExpression,
                     LispEnvironment& aEnvironment,
                     std::size_t aMaxChars)
{
    std::ostringstream stream;
    InfixPrinter infixprinter(aEnvironment.PreFix(),
                              aEnvironment.InFix(),
                              aEnvironment.PostFix(),
                              aEnvironment.Bodied());
    infixprinter.Print(aExpression, stream, aEnvironment);
    aResult.assign(stream.str());
    if (aMaxChars > 0 && aResult.size() > aMaxChars) {
        aResult.resize(aMaxChars - 3);
        aResult += "...";
    }
}

const LispString* SymbolName(LispEnvironment& aEnvironment,
                             const std::string& aSymbol)
{
    if (aSymbol[0] == '\"')
        return aEnvironment.HashTable().LookUp(
            aSymbol.substr(1, aSymbol.size() - 2));
    else
        return aEnvironment.HashTable().LookUp(aSymbol);
}
