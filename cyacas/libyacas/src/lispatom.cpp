
#include "yacas/lispatom.h"
#include "yacas/lisperror.h"
#include "yacas/numbers.h"
#include "yacas/standard.h"

#include <algorithm>
#include <cassert>

/// construct an atom from a string representation.
LispObject* LispAtom::New(LispEnvironment& aEnvironment,
                          const std::string& aString)
{
    if (IsNumber(aString, true)) // check if aString is a number (int or float)
        return new LispNumber(new LispString(aString),
                              aEnvironment.Precision());

    return new LispAtom(aEnvironment.HashTable().LookUp(aString));
}

LispAtom::LispAtom(const LispString* aString) : iString(aString)
{
    assert(aString);
}

const LispString* LispAtom::String()
{
    assert(iString);
    return iString;
}

//------------------------------------------------------------------------------
// LispSublist methods

LispSubList* LispSubList::New(LispObject* aSubList)
{
    return new LispSubList(aSubList);
}

// Deleting a list deletes its elements, and an element that is itself a list
// deletes its own elements, so deleting nested lists recurses once per level
// of nesting, which overflows the stack when the nesting is deep enough. The
// recursion is therefore cut off at max_release_depth: a list deleted at that
// depth puts its nodes in a queue and deletes them one by one, and a list
// deleted meanwhile (the node itself, or one held by e.g. an array that is
// being deleted) only adds its own nodes to the queue.
namespace {
    constexpr unsigned max_release_depth = 64;

    struct ReleaseState {
        unsigned depth = 0;
        LispPtr* queue = nullptr;
    };

    thread_local ReleaseState release_state;

    // Delete the nodes of aList one by one, as long as no other list refers
    // to them; the rest is shared, so dropping our reference to it deletes
    // nothing.
    void Release(LispPtr& aList)
    {
        while (!!aList && aList->use_count() == 1) {
            LispPtr node = aList;
            aList = node->Nixed();
            node->Nixed() = nullptr;
            // deleting the node may add nodes to the queue, and aList may be
            // the queue: don't assign to aList while the node is deleted
            node = nullptr;
        }
        aList = nullptr;
    }

    // Move the nodes of aList that no other list refers to to the front of
    // aQueue; dropping our reference to the rest deletes nothing.
    void Enqueue(LispPtr& aList, LispPtr& aQueue)
    {
        LispObject* last = nullptr;
        for (LispObject* p = aList; p && p->use_count() == 1; p = p->Nixed())
            last = p;

        if (last) {
            // in this order nothing is deleted here
            last->Nixed() = aQueue;
            aQueue = aList;
        }

        aList = nullptr;
    }
}

LispSubList::~LispSubList()
{
    if (!iSubList)
        return;

    ReleaseState& state = release_state;

    if (state.depth < max_release_depth) {
        ++state.depth;
        Release(iSubList);
        --state.depth;
    } else if (state.queue) {
        Enqueue(iSubList, *state.queue);
    } else {
        LispPtr queue;
        state.queue = &queue;
        Enqueue(iSubList, queue);
        Release(queue);
        state.queue = nullptr;
    }
}

//------------------------------------------------------------------------------
// LispGenericClass methods

LispGenericClass* LispGenericClass::New(GenericClass* aClass)
{
    return new LispGenericClass(aClass);
}

LispGenericClass::LispGenericClass(GenericClass* aClass) : iClass(aClass)
{
    assert(aClass != nullptr);
    aClass->iReferenceCount++;
}

LispGenericClass::~LispGenericClass()
{
    if (--iClass->iReferenceCount == 0)
        delete iClass;
}

GenericClass* LispGenericClass::Generic()
{
    return iClass;
}

//------------------------------------------------------------------------------
// LispNumber methods - proceed at your own risk

/// return a string representation in decimal
LispString* LispNumber::String()
{
    if (!iString) {
        assert(
            iNumber
                .ptr()); // either the string is null or the number but not both
        LispString* str = new LispString;
        // export the current number to string and store it as
        // LispNumber::iString
        iNumber->ToString(
            *str,
            bits_to_digits(std::max(1, iNumber->GetPrecision()), BASE10),
            BASE10);
        iString = str;
    }
    return iString;
}

/// Return a BigNumber object.
// Will create a BigNumber object out of a stored string, at given precision (in
// decimal) - that's why the aPrecision argument must be here - but only if no
// BigNumber object is already present
BigNumber* LispNumber::Number(int aBasePrecision)
{
    if (!iNumber) { // create and store a BigNumber out of string
        assert(iString.ptr());
        // aBasePrecision is in digits, not in bits, ok
        iNumber = new BigNumber(*iString, aBasePrecision, BASE10);
    }

    // check if the BigNumber object has enough precision, if not, extend it
    // (applies only to floats). Note that iNumber->GetPrecision() might be < 0
    else if (!iNumber->IsInt() &&
             iNumber->GetPrecision() <
                 (int)digits_to_bits(aBasePrecision, BASE10)) {
        if (iLiteral) // the string is the exact value, can extend precision
            iNumber = new BigNumber(*iString, aBasePrecision, BASE10);
    }
    return iNumber;
}
