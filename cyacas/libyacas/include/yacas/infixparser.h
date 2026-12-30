/** \file infixparser.h
 *  parsing and printing in the infix style.
 *
 */

#ifndef YACAS_INFIXPARSER_H
#define YACAS_INFIXPARSER_H

#include "lispparser.h"
#include "lispoperator.h"

#include <ostream>
#include <string_view>
#include <unordered_map>

class InfixParser final: public LispParser
{
public:
    InfixParser(LispTokenizer& aTokenizer,
                LispInput& aInput,
                LispEnvironment& aEnvironment,
                LispOperators& aPrefixOperators,
                LispOperators& aInfixOperators,
                LispOperators& aPostfixOperators,
                LispOperators& aBodiedOperators);

    void Parse(LispPtr& aResult) override;

public:
    LispOperators& iPrefixOperators;
    LispOperators& iInfixOperators;
    LispOperators& iPostfixOperators;
    LispOperators& iBodiedOperators;

private:
    void ParseCont(LispPtr& aResult);
};

class ParsedObject {
public:
    ParsedObject(InfixParser& aParser):
        iParser(aParser),
        iEndOfFile(false),
        iLookAhead(0),
        iResult(0)
    {
    }

    void Parse();

private:
    void ReadToken();
    void MatchToken(const LispString * aToken);
    void ReadExpression(int depth);
    void ReadAtom();
    void ReadPostfixOperators();

    /// Operators next to each other are read as one token, "!-" in n!-1 for
    /// instance. If the token can't be an operator here, but begins with one
    /// that can be here and be followed by the rest, keep only this operator
    /// and leave the rest to be read again. The longest such operator is taken.
    void SplitOperators(bool aAfterOperand);
    /// Does an operand begin immediately after the token?
    bool OperandFollows(bool aAfterOperand) const;
    bool BeginsWithOperator(const LispOperators& aOperators,
                            std::string_view aToken) const;

private:
    void GetOtherSide(int aNrArgsToCombine, int depth);
    void Combine(int aNrArgsToCombine);
    void InsertAtom(const LispString* aString);

private:
    void Fail(); // called when parsing fails, raising an exception

private:
    InfixParser& iParser;

private:
    bool iEndOfFile;
    const LispString* iLookAhead;

public:
    LispPtr iResult;
};


class InfixPrinter final: public LispPrinter
{
public:
    InfixPrinter(LispOperators& aPrefixOperators,
                 LispOperators& aInfixOperators,
                 LispOperators& aPostfixOperators,
                 LispOperators& aBodiedOperators)
        : iPrefixOperators(aPrefixOperators),
          iInfixOperators(aInfixOperators),
          iPostfixOperators(aPostfixOperators),
          iBodiedOperators(aBodiedOperators),
          iPrevLastChar(0),iCurrentEnvironment(nullptr){}

    void Print(
        const LispPtr& aExpression,
        std::ostream& aOutput,
        LispEnvironment& aEnvironment) override;

    void RememberLastChar(char aChar) override;
    char LastChar() const override;

private:
    void Print(
        const LispPtr& aExpression,
        std::ostream& aOutput,
        int iPrecedence);

    void WriteToken(std::ostream& aOutput, const std::string&  aString);

private:
    LispOperators& iPrefixOperators;
    LispOperators& iInfixOperators;
    LispOperators& iPostfixOperators;
    LispOperators& iBodiedOperators;
    char iPrevLastChar;
    LispEnvironment* iCurrentEnvironment;
};


#endif

