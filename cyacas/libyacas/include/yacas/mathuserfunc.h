#ifndef YACAS_MATHUSERFUNC_H
#define YACAS_MATHUSERFUNC_H

#include "lispuserfunc.h"
#include "patternclass.h"
#include "noncopyable.h"

#include <vector>

class TemplateExpander;

/// A mathematical function defined by several rules.
/// This is the basic class which implements functions in Yacas.
/// Evaluation is done by consulting a set of rewriting rules. The
/// body of the first rule that matches, is evaluated and this gives
/// the result of evaluating the function.

class BranchingUserFunction : public LispArityUserFunction
{
public:
  /// Structure containing name of parameter, whether it is put on hold, and
  /// whether it is a variable which the function binds.
  class BranchParameter {
  public:
    BranchParameter(const LispString* aParameter = nullptr, int aHold=false)
        : iParameter(aParameter), iHold(aHold) {}
    const LispString* iParameter;
    int iHold;
    bool iBound = false;
  };

  /// Abstract base class for rules.
  class BranchRuleBase {
  public:
    virtual ~BranchRuleBase() = default;
    virtual bool Matches(LispEnvironment& aEnvironment, LispPtr* aArguments) = 0;
    virtual int Precedence() const = 0;
    virtual LispPtr& Body() = 0;
  };

  /// A rule with a predicate.
  /// This rule matches if the predicate evaluates to #true.
  class BranchRule : public BranchRuleBase
  {
  public:
    BranchRule(int aPrecedence,LispPtr& aPredicate,LispPtr& aBody) : iPrecedence(aPrecedence),iBody(aBody),iPredicate(aPredicate)
    {
    }

    /// Return true if the rule matches.
    /// #iPredicate is evaluated in \a Environment. If the result
    /// IsTrue(), this function returns true.
    bool Matches(LispEnvironment& aEnvironment, LispPtr* aArguments);

    /// Access #iPrecedence.
    int Precedence() const;

    /// Access #iBody.
    LispPtr& Body();
  protected:
    BranchRule() : iPrecedence(0),iBody(),iPredicate() {};
  protected:
    int iPrecedence;
    LispPtr iBody;
    LispPtr iPredicate;
  };

  /// A rule that always matches.
  class BranchRuleTruePredicate : public BranchRule
  {
  public:
    BranchRuleTruePredicate(int aPrecedence,LispPtr& aBody)
    {
      iPrecedence = aPrecedence;
      iBody = (aBody);
    }
    /// Return #true, always.
    bool Matches(LispEnvironment& aEnvironment, LispPtr* aArguments);
  };

  /// A rule which matches if the corresponding PatternClass matches.
  class BranchPattern : public BranchRuleBase, NonCopyable
  {
  public:
    /// Constructor.
    /// \param aPrecedence precedence of the rule
    /// \param aPredicate generic object of type \c Pattern
    /// \param aBody body of the rule
    BranchPattern(int aPrecedence,LispPtr& aPredicate,LispPtr& aBody) : iPrecedence(aPrecedence),iBody(aBody),iPredicate(aPredicate),iPatternClass(nullptr)
    {
      GenericClass *gen = aPredicate->Generic();
      PatternClass* pat = dynamic_cast<PatternClass*>(gen);
      if (!pat)
        throw LispErrInvalidArg();
      iPatternClass = pat;
    }

    /// Return true if the corresponding pattern matches.
    bool Matches(LispEnvironment& aEnvironment, LispPtr* aArguments);

    /// Access #iPrecedence
    int Precedence() const;

    /// Access #iBody
    LispPtr& Body();

  protected:
    /// The precedence of this rule.
    int iPrecedence;

    /// The body of this rule.
    LispPtr iBody;

    /// Generic object of type \c Pattern containing #iPatternClass
    LispPtr iPredicate;

    /// The pattern that decides whether this rule matches.
    PatternClass *iPatternClass;
  };

  /// Constructor.
  /// \param aParameters linked list constaining the names of the arguments
  ///
  /// #iParamList and #iParameters are set from \a aParameters.
  /// \param aVariables whether the parameters are local variables in the rules
  BranchingUserFunction(LispPtr& aParameters, bool aVariables = true);

  /// Destructor.
  ~BranchingUserFunction();

  /// Evaluate the function on given arguments.
  /// \param aResult (on output) the result of the evaluation
  /// \param aEnvironment the underlying Lisp environment
  /// \param aArguments the arguments to the function
  ///
  /// First, all arguments are evaluated by the evaluator associated
  /// to \a aEnvironment, unless the \c iHold flag of the
  /// corresponding parameter is true. Then a new LispLocalFrame is
  /// constructed, in which the actual arguments are assigned to the
  /// names of the formal arguments, as stored in \c iParameter. Then
  /// all rules in #iRules are tried one by one. The body of the
  /// first rule that matches is evaluated, and the result is put in
  /// \a aResult. If no rule matches, \a aResult will recieve a new
  /// expression with evaluated arguments.
  void Evaluate(LispPtr& aResult,LispEnvironment& aEnvironment, LispPtr& aArguments) const override;

  /// Put an argument on hold.
  /// \param aVariable name of argument to put un hold
  ///
  /// The \c iHold flag of the corresponding argument is set. This
  /// implies that this argument is not evaluated by Evaluate().
  void HoldArgument(const LispString* aVariable) override;

  /// Declare an argument as a variable which the function binds.
  /// \param aVariable name of the argument
  ///
  /// The argument is a symbol or a list of symbols, such as the variable of an
  /// integral. Inside of the function it isn't the free variable of the same
  /// name. So what is known about the free one (LispEnvironment::Facts()) is
  /// hidden while the other arguments and the rules are evaluated.
  void BindArgument(const LispString* aVariable) override;

  /// Return the \c iHold flag of the parameter which gets the argument with
  /// index \a aIndex. If the number of arguments isn't fixed, the last
  /// parameter gets all the remaining ones.
  bool HoldsArgument(std::size_t aIndex) const override;

  /// Return true if the arity of the function equals \a aArity.
  bool IsArity(unsigned aArity) const override;

  /// Return the arity (number of arguments) of the function.
  unsigned Arity() const override;

  /// Add a BranchRule to the list of rules.
  /// \sa InsertRule()
  void DeclareRule(int aPrecedence, LispPtr& aPredicate, LispPtr& aBody) override;

  /// Add a BranchRuleTruePredicate to the list of rules.
  /// \sa InsertRule()
  void DeclareRule(int aPrecedence, LispPtr& aBody) override;

  /// Add a BranchPattern to the list of rules.
  /// \sa InsertRule()
  void DeclarePattern(int aPrecedence, LispPtr& aPredicate, LispPtr& aBody) override;

  /// Insert any BranchRuleBase object in the list of rules.
  /// This function does the real work for DeclareRule() and
  /// DeclarePattern(): it inserts the rule in #iRules, while
  /// keeping it sorted. The algorithm is \f$O(\log n)\f$, where
  /// \f$n\f$ denotes the number of rules.
  void InsertRule(int aPrecedence,BranchRuleBase* newRule);

  /// Return the argument list, stored in #iParamList
  const LispPtr& ArgList() const override;

protected:
  /// Evaluate the arguments which are bound variables, unless they are on hold.
  /// \param aArguments the call
  /// \param aValues (on exit) the values of these arguments
  /// \return the facts which aren't about them
  LispPtr EvaluateBound(LispEnvironment& aEnvironment, LispPtr& aArguments, LispPtr* aValues) const;

  /// Return the index of the rule to be tried after a rule didn't match.
  /// \param aIndex index of this rule before it was tried
  /// \param aRule the rule
  std::size_t NextRule(std::size_t aIndex, const BranchRuleBase* aRule) const;

  /// List of arguments, with corresponding \c iHold property.
  std::vector<BranchParameter> iParameters;

  /// List of rules, sorted on precedence.
  std::vector<BranchRuleBase*> iRules;

  /// List of arguments
  LispPtr iParamList;

  /// True if one of the arguments is a bound variable
  bool iBinds = false;

  /// True if the parameters are local variables in the rules
  bool iVariables;
};

class ListedBranchingUserFunction final: public BranchingUserFunction
{
public:
  ListedBranchingUserFunction(LispPtr& aParameters);
  bool IsArity(unsigned aArity) const override;
  void Evaluate(LispPtr& aResult,LispEnvironment& aEnvironment, LispPtr& aArguments) const override;
};


class MacroUserFunction : public BranchingUserFunction
{
public:
  MacroUserFunction(LispPtr& aParameters);
  void Evaluate(LispPtr& aResult,LispEnvironment& aEnvironment, LispPtr& aArguments) const override;

  /// An error: the expansion is evaluated as if it were written in place of the
  /// call, so a macro has no variables of its own.
  void BindArgument(const LispString* aVariable) override;

  /// Expand a call without evaluating the result, which is the body of the
  /// first rule that matches with the arguments filled in. If there is no such
  /// rule, the result is the call itself and false is returned. aExpander has
  /// to be kept until the result has been evaluated.
  virtual bool Expand(LispPtr& aResult,
                      LispEnvironment& aEnvironment,
                      LispPtr& aArguments,
                      TemplateExpander& aExpander) const;
};


class ListedMacroUserFunction final: public MacroUserFunction
{
public:
  ListedMacroUserFunction(LispPtr& aParameters);
  bool IsArity(unsigned aArity) const override;
  void Evaluate(LispPtr& aResult,LispEnvironment& aEnvironment, LispPtr& aArguments) const override;
  bool Expand(LispPtr& aResult,
              LispEnvironment& aEnvironment,
              LispPtr& aArguments,
              TemplateExpander& aExpander) const override;

private:
  /// Put the arguments that belong to the last parameter into a list.
  void ListArguments(LispPtr& aResult,
                     LispEnvironment& aEnvironment,
                     LispPtr& aArguments) const;
};




#endif

