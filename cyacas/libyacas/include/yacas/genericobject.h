#ifndef YACAS_GENERICOBJECT_H
#define YACAS_GENERICOBJECT_H

#include <atomic>
#include <cstdint>

/// Abstract class which can be put inside a LispGenericClass.
class GenericClass {
public:
    GenericClass() = default;
    GenericClass(const GenericClass&) = delete;
    GenericClass& operator=(const GenericClass&) = delete;
    virtual ~GenericClass() = default;

    virtual const char* TypeName() const = 0;

    /// Objects are numbered in the order they are created in, so that they can
    /// be sorted.
    std::uint64_t Number() const { return iNumber; }

public:
    unsigned iReferenceCount = 0; //TODO: perhaps share the method of reference counting with how it is done in other places

private:
    static std::uint64_t NextNumber()
    {
        static std::atomic<std::uint64_t> number(0);
        return ++number;
    }

    const std::uint64_t iNumber = NextNumber();
};

#endif

