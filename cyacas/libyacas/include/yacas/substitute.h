#ifndef YACAS_SUBSTITUTE_H
#define YACAS_SUBSTITUTE_H

#include "lispobject.h"
#include "lispenvironment.h"
#include "noncopyable.h"

#include <utility>
#include <vector>

/** Behaviour for substituting sub-expressions.
 */
class SubstBehaviourBase {
public:
    virtual ~SubstBehaviourBase() = default;
    virtual bool Matches(LispPtr& aResult, LispPtr& aElement) = 0;
};

/** main routine that can perform substituting of expressions
 */
void InternalSubstitute(LispPtr& aTarget, LispPtr& aSource,
                        SubstBehaviourBase& aBehaviour);


/** Substing one expression for another. The simplest form
 * of substitution
 */
class SubstBehaviour final: public SubstBehaviourBase
{
public:
    SubstBehaviour(LispEnvironment& aEnvironment,LispPtr& aToMatch,
                  LispPtr& aToReplaceWith);
    bool Matches(LispPtr& aResult, LispPtr& aElement) override;
private:
    LispEnvironment& iEnvironment;
    LispPtr& iToMatch;
    LispPtr& iToReplaceWith;
};

/** subst behaviour for changing the local variables to have unique
 * names.
 */
class LocalSymbolBehaviour final: public SubstBehaviourBase
{
public:
    LocalSymbolBehaviour(
        LispEnvironment& aEnvironment,
        const std::vector<const LispString*>&& aOriginalNames,
        const std::vector<const LispString*>&& aNewNames);

    bool Matches(LispPtr& aResult, LispPtr& aElement) override;

private:
    LispEnvironment& iEnvironment;
    std::vector<const LispString*> iOriginalNames;
    std::vector<const LispString*> iNewNames;
};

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
 * The new names are only unique as long as the expander exists, so it has to be
 * kept until the expression has been evaluated.
 */
class TemplateExpander final: NonCopyable
{
public:
    enum Kind { Backquote, Macro };

    TemplateExpander(LispEnvironment& aEnvironment, Kind aKind);
    ~TemplateExpander();

    /// Expand a template. For a macro, the local frame with its parameters has
    /// to be the current one. To be called once.
    void Expand(LispPtr& aResult, LispPtr& aTemplate);

private:
    using Renaming = std::pair<const LispString*, LispPtr>;

    void FindLocals(LispPtr& aTerm);
    void RenameLocals();
    bool IsParameter(const LispString* aName) const;
    /// The new name of a variable declared in the template, or nullptr
    const LispPtr* NewName(const LispString* aName) const;
    void ExpandTerm(LispPtr& aResult, LispPtr& aTerm, bool aNested);
    void ExpandArguments(LispPtr& aResult,
                         LispPtr& aHead,
                         LispPtr& aArguments,
                         bool aNested);
    bool Unquote(LispPtr& aResult, LispPtr& aTerm, bool aNested);
    void CheckHasValue(const LispString& aFunction) const;

    LispEnvironment& iEnvironment;
    const Kind iKind;
    /// variables declared in the template, with their new names
    std::vector<Renaming> iLocals;
    bool iRenamed;
};

#endif

