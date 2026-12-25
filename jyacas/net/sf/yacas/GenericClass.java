package net.sf.yacas;

import java.util.concurrent.atomic.AtomicLong;

/// Abstract class which can be put inside a LispGenericClass.
abstract class GenericClass {
    public abstract String TypeName();

    /// Objects are numbered in the order they are created in, so that they can
    /// be sorted.
    public final long Number() {
        return iNumber;
    }

    private static final AtomicLong iLastNumber = new AtomicLong();
    private final long iNumber = iLastNumber.incrementAndGet();
}
