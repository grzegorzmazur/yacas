package net.sf.yacas;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/// An expression which is evaluated when its value is needed, and only once.
///
/// It keeps the values of the local variables which occur in the expression,
/// and it is evaluated at the precision, in the numeric mode and with the facts
/// with which it was created, so that the value doesn't depend on where it is
/// needed.
final class DelayedClass extends GenericClass {

    private enum State { PENDING, EVALUATING, EVALUATED }

    DelayedClass(LispEnvironment aEnvironment, LispObject aExpression) throws Exception {
        iExpression = aExpression;
        iPrecision = aEnvironment.Precision();
        iNumericMode = aEnvironment.NumericMode();
        iFacts = aEnvironment.Facts();
        iSecure = aEnvironment.iSecure;
        KeepLocals(aEnvironment);
    }

    @Override
    public String TypeName() {
        return "\"Delayed\"";
    }

    /// The value of aObject if this is a delayed expression, and aObject
    /// otherwise.
    static LispObject Force(LispEnvironment aEnvironment, LispObject aObject) throws Exception {
        // The value can be a delayed expression again. These are followed in a
        // loop and all get the final value, so there can be any number of them.
        List<DelayedClass> chain = new ArrayList<>();
        LispObject current = aObject;

        try {
            while (current.Generic() instanceof DelayedClass) {
                DelayedClass delayed = (DelayedClass) current.Generic();

                if (delayed.iState == State.EVALUATED) {
                    current = delayed.iValue;
                    break;
                }

                if (delayed.iState == State.EVALUATING)
                    throw new YacasException("A delayed expression needs its own value");

                chain.add(delayed);
                current = delayed.Evaluate(aEnvironment);
            }

            for (DelayedClass delayed : chain)
                delayed.SetValue(current);
        } finally {
            // if there was an error, they have to be evaluated again
            for (DelayedClass delayed : chain)
                if (delayed.iState == State.EVALUATING)
                    delayed.iState = State.PENDING;
        }

        return current.Copy(false);
    }

    private void KeepLocals(LispEnvironment aEnvironment) throws Exception {
        // not recursive, as expressions can be nested deeply
        Deque<LispObject> pending = new ArrayDeque<>();
        pending.push(iExpression);

        while (!pending.isEmpty()) {
            LispObject object = pending.pop();

            LispPtr list = object.SubList();
            if (list != null) {
                for (LispObject p = list.Get(); p != null; p = p.Next().Get())
                    pending.push(p);
                continue;
            }

            // neither a number nor a generic object
            if (!(object instanceof LispAtom))
                continue;

            LispPtr local = aEnvironment.FindLocal(object.String());
            if (local != null)
                iLocals.put(object.String(), local.Get());
        }
    }

    private LispObject Evaluate(LispEnvironment aEnvironment) throws Exception {
        iState = State.EVALUATING;

        final int precision = aEnvironment.Precision();
        final boolean numericMode = aEnvironment.NumericMode();
        final LispObject facts = aEnvironment.Facts();
        final boolean secure = aEnvironment.iSecure;

        aEnvironment.PushLocalFrame(true);
        try {
            aEnvironment.SetPrecision(iPrecision);
            aEnvironment.SetNumericMode(iNumericMode);
            aEnvironment.SetFacts(iFacts);
            aEnvironment.iSecure = secure || iSecure;

            for (Map.Entry<String, LispObject> local : iLocals.entrySet())
                aEnvironment.NewLocal(local.getKey(), local.getValue());

            LispPtr result = new LispPtr();
            aEnvironment.iEvaluator.Eval(aEnvironment, result, new LispPtr(iExpression));
            return result.Get();
        } finally {
            aEnvironment.PopLocalFrame();
            aEnvironment.iSecure = secure;
            aEnvironment.SetFacts(facts);
            aEnvironment.SetNumericMode(numericMode);
            aEnvironment.SetPrecision(precision);
        }
    }

    private void SetValue(LispObject aValue) {
        iValue = aValue;
        iState = State.EVALUATED;
        iExpression = null;
        iFacts = null;
        iLocals.clear();
    }

    private State iState = State.PENDING;
    private LispObject iExpression;
    private LispObject iValue;

    /// Local variables which occur in the expression. The value is null for a
    /// variable which had none.
    private final Map<String, LispObject> iLocals = new HashMap<>();
    private final int iPrecision;
    private final boolean iNumericMode;
    private LispObject iFacts;
    private final boolean iSecure;
}
