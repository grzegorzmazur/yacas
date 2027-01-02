/** \file lispenvironment.h
 *  General environment access.
 *
 */

#ifndef YACAS_LISPENVIRONMENT_H
#define YACAS_LISPENVIRONMENT_H

#include "lispobject.h"
#include "lisphash.h"
#include "lispevalhash.h"
#include "lispuserfunc.h"
#include "deffile.h"
#include "lisperror.h"
#include "lispio.h"
#include "stringio.h"
#include "lispglobals.h"
#include "lispoperator.h"
#include "xmltokenizer.h"
#include "errors.h"
#include "noncopyable.h"

#include <atomic>
#include <string>
#include <sstream>
#include <vector>
#include <deque>
#include <memory>

#include <unordered_map>
#include <unordered_set>

typedef std::unordered_set<LispStringSmartPtr, std::hash<const LispString*> > LispIdentifiers;


class LispDefFiles;

class LispInput;
class LispOutput;
class LispPrinter;
class LispUserFunction;
class LispMultiUserFunction;
class LispEvaluatorBase;
class BasicEvaluator;
class DefaultDebugger;
class LispEnvironment;


/// The Lisp environment.
/// This huge class is the central class of the Yacas program. It
/// implements a dialect of Lisp.

class LispEnvironment: NonCopyable {
public:
  /// \name Constructor and destructor
  //@{
  LispEnvironment(YacasCoreCommands &aCoreCommands,
                  LispUserFunctions& aUserFunctions,
                  LispGlobal& aGlobals,
                  LispHashTable& aHashTable,
                  std::ostream& aOutput,
                  LispPrinter& aPrinter,
                  LispOperators &aPreFixOperators,
                  LispOperators &aInFixOperators,
                  LispOperators &aPostFixOperators,
                  LispOperators &aBodiedOperators,
                  LispIdentifiers& protected_symbols,
                  LispInput*    aCurrentInput);
  ~LispEnvironment();
  //@}

public:
  /// \name Lisp variables
  //@{

  /// Assign a value to a Lisp variable.
  /// \param aString name of the variable
  /// \param aValue value to be assigned to \a aString
  ///
  /// If there is a local variable with the name \a aString, the
  /// object \a aValue is assigned to it. Otherwise, a
  /// LispGlobalVariable is constructed, and it is associated with
  /// \a aValue in #iGlobals.
  /// \sa FindLocal
  void SetVariable(const LispString* aString, const LispPtr& aValue, bool aGlobalLazyVariable);

  /// Get the value assigned to a variable.
  /// \param aVariable name of the variable
  /// \param aResult (on exit) value of \a aVariable
  ///
  /// - If there is a local variable with the name \a aString,
  ///   \a aResult is set to point to the value assigned to this local
  ///   variable.
  /// - If there is a global variable \a aString which isn't lazy, its
  ///   value is returned via \a aResult.
  /// - If there is a lazy global variable \a aString, its value is
  ///   evaluated. In exact mode this is done once, and the result is
  ///   assigned back to the variable. In numeric mode, and while there are
  ///   facts, it is done each time, and the variable isn't changed.
  /// - Otherwise, \a aResult is set to #nullptr.
  void GetVariable(const LispString* aVariable, LispPtr& aResult);

  void UnsetVariable(const LispString * aString);
  void PushLocalFrame(bool aFenced);
  void PopLocalFrame();
  void NewLocal(const LispString* aVariable, LispObject* aValue);

  /// True if there is a local variable with this name which is visible in the
  /// current scope. Its value, which is null if it has none, is returned via
  /// \a aValue.
  bool GetLocal(const LispString* aVariable, LispPtr& aValue);

  /// True if the variable is defined in the current local frame itself, and not
  /// only in one that is visible from it.
  bool IsInCurrentFrame(const LispString* aVariable) const;

  /// Declares the global variables which occur in aExpression as local ones
  /// without a value, so that they stand for themselves in the current frame.
  /// Lazy variables, like I and %, are left out.
  void HideGlobals(const LispPtr& aExpression);
  void CurrentLocals(LispPtr& aResult);
  void GlobalVariables(LispPtr& aResult);
  //@}

public:
  /// \name Lisp functions
  //@{

  /// Return the #iCoreCommands attribute.
  const YacasCoreCommands& CoreCommands() const;
  const LispUserFunctions& UserFunctions() const;

  /// Add a command to the list of core commands.
  /// \param aEvaluatorFunc C function evaluating the core command
  /// \param aString name of the command
  /// \param aNrArgs number of arguments
  /// \param aFlags flags, see YacasEvaluator::FunctionFlags
  void SetCommand(YacasEvalCaller aEvaluatorFunc, const char* aString,int aNrArgs,int aFlags);

  void RemoveCoreCommand(char* aString);

  inline  LispHashTable& HashTable();
  LispUserFunction* UserFunction(LispPtr& aArguments);
  LispUserFunction* UserFunction(const LispString* aName,int aArity);

  /// Return LispMultiUserFunction with given name.
  /// \param aArguments name of the multi user function
  ///
  /// The table of user functions, #iUserFunctions, is consulted. If
  /// a user function with the given name exists, it is returned.
  /// Otherwise, a new LispMultiUserFunction is constructed, added
  /// to #iUserFunctions, and returned.
  LispMultiUserFunction* MultiUserFunction(const LispString* aArguments);

  LispDefFiles& DefFiles();
  /// Declare a function whose parameters aren't local variables, because all its
  /// rules are patterns and only use the variables of these. The parameters are
  /// called arg1, arg2, ... for HoldArgument() and BindArgument().
  void DeclareRuleBase(const LispString* aOperator, int aArity);

  void DeclareRuleBase(const LispString* aOperator, LispPtr& aParameters,
                       int aListed);
  void DeclareMacroRuleBase(const LispString* aOperator, LispPtr& aParameters,
                       int aListed);
  void DefineRule(const LispString* aOperator,int aArity,
                          int aPrecedence, LispPtr& aPredicate,
                          LispPtr& aBody);
  void DefineRulePattern(const LispString* aOperator,int aArity,
                         int aPrecedence, LispPtr& aPredicate,
                         LispPtr& aBody);


  void UnFenceRule(const LispString* aOperator,int aArity);
  void Retract(const LispString* aOperator,int aArity);
  void HoldArgument(const LispString* aOperator, const LispString* aVariable);

  /// Declare that the argument aVariable of aOperator is a variable which the
  /// function binds. \sa BranchingUserFunction::BindArgument()
  void BindArgument(const LispString* aOperator, const LispString* aVariable);

  void Protect(const LispString*);
  void UnProtect(const LispString*);
  bool Protected(const LispString*) const;
  //@}

public:
  /// \name Precision
  //@{

  /// set precision to a given number of decimal digits
  void SetPrecision(int aPrecision);
  int Precision(void) const;
  int BinaryPrecision(void) const;
  //@}

public:
  /// True while an expression is evaluated by V.
  bool VerboseMode() const;
  void SetVerboseMode(bool aVerboseMode);

  /// \name Numeric mode
  //@{

  /// true while an expression is evaluated by N, but not by NonN inside of it
  bool NumericMode() const;
  void SetNumericMode(bool aNumericMode);

  /// Declare a constant which has a value only in numeric mode.
  /// In numeric mode, unless there is a variable with this name, the value of
  /// \a aName is that of \a aExpression at the current precision. The
  /// expression is evaluated each time, so it should keep its value itself.
  void SetNumericConstant(const LispString* aName, const LispPtr& aExpression);
  //@}

  /// \name Facts
  /// What is known about symbols, such as x>0: a list whose elements can be any
  /// expressions. An element is about the symbols which occur in it; the rest of
  /// its meaning is up to the library.
  //@{

  /// the list, or null if nothing is known
  const LispPtr& Facts() const;
  /// \param aFacts a list, which may be empty, or null
  void SetFacts(const LispPtr& aFacts);
  //@}

public:
  void SetPrettyPrinter(const LispString* aPrettyPrinter);
  const LispString* PrettyPrinter();

  void SetPrettyReader(const LispString* aPrettyReader);
  const LispString* PrettyReader();

public:
  int GetUniqueId();
public:
  LispPrinter& CurrentPrinter();

public:
  /// \name Operators
  //@{
  LispOperators& PreFix();
  LispOperators& InFix();
  LispOperators& PostFix();
  LispOperators& Bodied();
  //@}

public:
  /// \name Input and output
  //@{
  LispInput* CurrentInput();
  void SetCurrentInput(LispInput* aInput);
public:
  std::ostream& CurrentOutput();
  void SetCurrentOutput(std::ostream&);
  //@}

protected:
  /// current precision for user interaction, in decimal and in binary
  int iPrecision;
  int iBinaryPrecision;
public:
  std::vector<std::string> iInputDirectories;
  //DeletingLispCleanup iCleanup;
  int iEvalDepth;
  int iMaxEvalDepth;
  /// Number of expanded templates with local variables of their own which are
  /// being evaluated. See TemplateExpander.
  int iExpansionDepth;
#ifdef YACAS_NO_ATOMIC_TYPES
  volatile bool
#else
  std::atomic_bool
#endif // YACAS_NO_ATOMIC_TYPES
    stop_evaluation;
  LispEvaluatorBase* iEvaluator;

public: // Error information when some error occurs.
  InputStatus iInputStatus;
  bool secure;
public: // pre-found
  RefPtr<LispObject> iTrue;
  RefPtr<LispObject> iFalse;

  RefPtr<LispObject> iEndOfFile;
  RefPtr<LispObject> iEndStatement;
  RefPtr<LispObject> iProgOpen;
  RefPtr<LispObject> iProgClose;
  RefPtr<LispObject> iNth;
  RefPtr<LispObject> iBracketOpen;
  RefPtr<LispObject> iBracketClose;
  RefPtr<LispObject> iListOpen;
  RefPtr<LispObject> iListClose;
  RefPtr<LispObject> iComma;
  RefPtr<LispObject> iList;
  RefPtr<LispObject> iProg;

  int iLastUniqueId;

public: // Error reporting
  std::ostringstream iErrorOutput;
  DefaultDebugger* iDebugger;

private:
    LispPtr *FindLocal(const LispString * aVariable);

    void GetNumericConstant(const LispString* aName, LispPtr& aResult);

    bool iVerboseMode = false;
    bool iNumericMode = false;
    LispPtr iFacts;
    // the expressions which give the values of the constants
    std::unordered_map<LispStringSmartPtr,
                       LispPtr,
                       std::hash<const LispString*>>
        iNumericConstants;

    struct LispLocalVariable {
        LispLocalVariable(const LispString* var, LispObject* val):
            var(var), val(val)
        {
        }


        LispStringSmartPtr var;
        LispPtr val;
    };

    struct LocalVariableFrame {
        LocalVariableFrame(std::size_t first, bool fenced):
        first(first), fenced(fenced)
        {
        }

        std::size_t first;
        bool fenced;
    };

    std::vector<LispLocalVariable> _local_vars;
    std::vector<LocalVariableFrame> _local_frames;

public:
  std::ostream* iInitialOutput;
  // the last character printed there, while another output is in use
  char iInitialOutputLastChar = 0;

private:
  /// Hash of core commands with associated YacasEvaluator
  YacasCoreCommands& iCoreCommands;

  LispUserFunctions& iUserFunctions;
  LispHashTable& iHashTable;
  LispDefFiles   iDefFiles;
  LispPrinter&   iPrinter;
  std::ostream*    iCurrentOutput;

  /// Hash of global variables with their values
  LispGlobal&    iGlobals;

  LispOperators& iPreFixOperators;
  LispOperators& iInFixOperators;
  LispOperators& iPostFixOperators;
  LispOperators& iBodiedOperators;

  LispIdentifiers& protected_symbols;

  LispInput* iCurrentInput;

  const LispString* iPrettyReader;
  const LispString* iPrettyPrinter;
public:
  LispTokenizer iDefaultTokenizer;
  XmlTokenizer  iXmlTokenizer;
  LispTokenizer* iCurrentTokenizer;

  std::deque<LispPtr> iStack;

public:
  /// The state of type T that a part of the library keeps for this
  /// environment, made on first use and destroyed with the environment, so
  /// that sessions don't share it and it doesn't outlive its session. T
  /// should be a type of that part's own: each type has one slot.
  template <typename T>
  T& State();

private:
  // a slot for each T, found by the address of a variable that State<T>
  // has, so no RTTI is needed; emptied first in the destructor
  std::unordered_map<const void*, std::shared_ptr<void>> iStates;
};

template <typename T>
T& LispEnvironment::State()
{
    // not const: a linker may fold identical constants into one
    static char slot;
    std::shared_ptr<void>& state = iStates[&slot];
    if (!state)
        state = std::make_shared<T>();
    return *static_cast<T*>(state.get());
}

inline int LispEnvironment::Precision(void) const
{
    return iPrecision;
}

inline int LispEnvironment::BinaryPrecision(void) const
{
  return iBinaryPrecision;
}

inline bool LispEnvironment::VerboseMode() const
{
    return iVerboseMode;
}

inline void LispEnvironment::SetVerboseMode(bool aVerboseMode)
{
    iVerboseMode = aVerboseMode;
}

inline bool LispEnvironment::NumericMode() const
{
    return iNumericMode;
}

inline void LispEnvironment::SetNumericMode(bool aNumericMode)
{
    iNumericMode = aNumericMode;
}

inline const LispPtr& LispEnvironment::Facts() const
{
    return iFacts;
}



inline const YacasCoreCommands& LispEnvironment::CoreCommands() const
{
    return iCoreCommands;
}

inline const LispUserFunctions& LispEnvironment::UserFunctions() const
{
    return iUserFunctions;
}

inline LispHashTable& LispEnvironment::HashTable()
{
    return iHashTable;
}



// Local lisp stack, unwindable by the exception handler
class LispLocalFrame
{
public:
    LispLocalFrame(LispEnvironment& aEnvironment, bool aFenced)
        : iEnvironment(aEnvironment)
    {
        iEnvironment.PushLocalFrame(aFenced);
    };

    virtual ~LispLocalFrame()
    {
        iEnvironment.PopLocalFrame();
    };

private:
    LispEnvironment& iEnvironment;
};



/// Switches numeric mode on or off for as long as it lives, so that the mode is
/// restored also when an error propagates.
class LispLocalNumericMode: NonCopyable
{
public:
  LispLocalNumericMode(LispEnvironment& aEnvironment, bool aNumericMode)
      : iEnvironment(aEnvironment), iPrevious(aEnvironment.NumericMode())
  {
    iEnvironment.SetNumericMode(aNumericMode);
  }
  ~LispLocalNumericMode() { iEnvironment.SetNumericMode(iPrevious); }

private:
  LispEnvironment& iEnvironment;
  const bool iPrevious;
};

/// Replaces the facts for as long as it lives.
class LispLocalFacts: NonCopyable
{
public:
  LispLocalFacts(LispEnvironment& aEnvironment, const LispPtr& aFacts)
      : iEnvironment(aEnvironment), iPrevious(aEnvironment.Facts())
  {
    iEnvironment.SetFacts(aFacts);
  }
  ~LispLocalFacts() { iEnvironment.SetFacts(iPrevious); }

private:
  LispEnvironment& iEnvironment;
  const LispPtr iPrevious;
};

/// Switches verbose mode on for as long as it lives.
class LispLocalVerboseMode: NonCopyable
{
public:
  explicit LispLocalVerboseMode(LispEnvironment& aEnvironment)
      : iEnvironment(aEnvironment), iPrevious(aEnvironment.VerboseMode())
  {
    iEnvironment.SetVerboseMode(true);
  }
  ~LispLocalVerboseMode() { iEnvironment.SetVerboseMode(iPrevious); }

private:
  LispEnvironment& iEnvironment;
  const bool iPrevious;
};

/// Sets the precision for as long as it lives.
class LispLocalPrecision: NonCopyable
{
public:
  LispLocalPrecision(LispEnvironment& aEnvironment, int aPrecision)
      : iEnvironment(aEnvironment), iPrevious(aEnvironment.Precision())
  {
    iEnvironment.SetPrecision(aPrecision);
  }
  ~LispLocalPrecision() { iEnvironment.SetPrecision(iPrevious); }

private:
  LispEnvironment& iEnvironment;
  const int iPrevious;
};


class LispSecureFrame
{
public:
  LispSecureFrame(LispEnvironment& aEnvironment):
      iEnvironment(aEnvironment), previous_secure(aEnvironment.secure)
  {
    iEnvironment.secure = true;
  };
  virtual ~LispSecureFrame()
  {
    iEnvironment.secure = previous_secure;
  };
private:
  LispEnvironment& iEnvironment;
  bool previous_secure;
};


// LispLocalInput takes ownership over the LispInput class
class LispLocalInput: NonCopyable
{
public:
  LispLocalInput(LispEnvironment& aEnvironment, LispInput* aInput)
      : iEnvironment(aEnvironment),iPreviousInput(iEnvironment.CurrentInput())
  {
    iEnvironment.SetCurrentInput(aInput);
  };
  virtual ~LispLocalInput()
  {
    iEnvironment.SetCurrentInput(iPreviousInput);
  };

private:
  LispEnvironment& iEnvironment;
  LispInput* iPreviousInput;
};


// LispLocalInput takes ownership over the LispInput class
// Each output has its own last printed character: the first token of a new one
// needs no space before it, whatever has been printed elsewhere.
class LispLocalOutput: NonCopyable
{
public:
  LispLocalOutput(LispEnvironment& aEnvironment, std::ostream& aOutput);
  virtual ~LispLocalOutput();

private:
  LispEnvironment& iEnvironment;
  std::ostream* iPreviousOutput;
  char iPreviousLastChar;
};

class LispLocalEvaluator: NonCopyable
{
public:
  LispLocalEvaluator(LispEnvironment& aEnvironment,LispEvaluatorBase* aNewEvaluator);
  ~LispLocalEvaluator();

private:
  LispEvaluatorBase* iPreviousEvaluator;
  LispEnvironment& iEnvironment;
};

class LispLocalTrace: NonCopyable
{
public:
  LispLocalTrace(LispUserFunction* aUserFunc);
  ~LispLocalTrace();
private:
  LispUserFunction* iUserFunc;
};

inline void LispEnvironment::SetPrettyReader(const LispString* aPrettyReader)
{
  iPrettyReader = aPrettyReader;
}
inline const LispString* LispEnvironment::PrettyReader()
{
  return iPrettyReader;
}

inline void LispEnvironment::SetPrettyPrinter(const LispString * aPrettyPrinter)
{
  iPrettyPrinter = aPrettyPrinter;
}
inline const LispString* LispEnvironment::PrettyPrinter()
{
  return iPrettyPrinter;
}


#endif
