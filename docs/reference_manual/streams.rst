=======
Streams
=======

A stream is a sequence whose elements are computed when they are needed, so it
doesn't need to have an end. Each element is computed only once.

A stream consists of its first element and of a delayed expression for the rest
(see :func:`Delay`). A list is a stream as well, one which has been computed
completely, and the empty list is the end of a stream. So all functions here can
also be used with lists.

.. note:: Streams are available only in cyacas so far.

.. function:: Stream(head, rest)

   create a stream

   :param head: the first element
   :param rest: an expression whose value is a stream or a list

   ``rest`` is evaluated when the second element is needed. The local variables
   in it keep the values which they have when :func:`Stream` is called.

   A stream can be defined by itself, if it is a global variable.

   :Example:

   ::

      In> Powers(n,k) := Stream(n^k, Powers(n,k+1))
      Out> True
      In> StreamTake(Powers(3,0), 6)
      Out> {1,3,9,27,81,243}

   The Fibonacci numbers, where each is the sum of the two before::

      In> fib := Stream(0, Stream(1, StreamMap("+", fib, StreamTail(fib))))
      Out> Stream(0,Delay(...))
      In> StreamTake(fib, 10)
      Out> {0,1,1,2,3,5,8,13,21,34}
      In> StreamNth(fib, 101)
      Out> 354224848179261915075

.. function:: IsStream(expr)

   check for a stream

   :param expr: expression to test

   The value is :data:`True` for a stream, and also for a list.

.. function:: StreamHead(stream)

   first element of a stream

.. function:: StreamTail(stream)

   stream without its first element

   Both give an error if there is no element.

.. function:: StreamTake(stream, n)

   list of the first ``n`` elements

   :param stream: a stream
   :param n: number of elements

   If the stream has fewer elements, all of them are returned.

   :Example:

   ::

      In> StreamTake(StreamFrom(1), 5)
      Out> {1,2,3,4,5}

.. function:: StreamDrop(stream, n)

   stream without its first ``n`` elements

.. function:: StreamNth(stream, n)

   the ``n``-th element, where the first one has the number 1

.. function:: StreamFrom(n)
              StreamFrom(n, step)

   the stream ``n``, ``n+step``, ``n+2*step``, ...

   :param n: the first element
   :param step: the difference of two elements, 1 by default

.. function:: StreamIterate(func, x)

   the stream ``x``, ``func(x)``, ``func(func(x))``, ...

   :param func: name of a function, or a pure function
   :param x: the first element

   :Example:

   Newton's method for the square root of 2::

      In> StreamTake(StreamIterate(Lambda({x},(x+2/x)/2), 1), 5)
      Out> {1,3/2,17/12,577/408,665857/470832}

.. function:: StreamMap(func, stream)
              StreamMap(func, stream1, stream2)

   apply a function to all elements

   :param func: name of a function, or a pure function

   With two streams, the function is applied to their first elements, their
   second elements, etc., as far as both have elements.

   The function is evaluated later, when the local variables of the caller don't
   exist any more. So in a pure function, the value of a local variable has to be
   inserted with the backquote::

      In> Multiples(k) := StreamMap(`Lambda({n},n*@k), StreamFrom(1))
      Out> True
      In> StreamTake(Multiples(7), 4)
      Out> {7,14,21,28}

.. function:: StreamSelect(pred, stream)

   the elements for which a predicate is true

   :param pred: name of a function, or a pure function

   The search for the first such element begins immediately. It goes on forever
   if the stream has no end and none of its elements is suitable.

   :Example:

   ::

      In> StreamTake(StreamSelect("IsPrime", StreamFrom(1)), 10)
      Out> {2,3,5,7,11,13,17,19,23,29}
      In> StreamHead(StreamSelect(Lambda({n},n^2>1000), StreamFrom(1)))
      Out> 32

.. function:: StreamTaylor(var, at, expr)

   the coefficients of a Taylor series

   :param var: variable
   :param at: point around which the expression is expanded
   :param expr: expression

   The elements are the coefficients of ``1``, ``var-at``, ``(var-at)^2``, ... in
   the Taylor series of ``expr``. In contrast to :func:`Taylor`, the number of
   terms doesn't have to be known in advance. If there is no such series,
   or if it isn't known, this gives an error.

   :Example:

   ::

      In> StreamTake(StreamTaylor(x,0,Tan(x)), 8)
      Out> {0,1,0,1/3,0,2/15,0,17/315}

   .. seealso:: :func:`Taylor`

.. function:: StreamMultiply(stream1, stream2)

   the coefficients of the product of two power series

.. function:: StreamDivide(stream1, stream2)

   the coefficients of the quotient of two power series

   A list is used as a polynomial. The first coefficient of the divisor must not
   be zero.

   :Example:

   The generating function of the Fibonacci numbers is ``1/(1-x-x^2)``::

      In> StreamTake(StreamDivide({1}, {1,-1,-1}), 8)
      Out> {1,1,2,3,5,8,13,21}

   That of the Catalan numbers satisfies ``c(x)=1+x*c(x)^2``::

      In> c := Stream(1, StreamMultiply(c, c))
      Out> Stream(1,Delay(...))
      In> StreamTake(c, 9)
      Out> {1,1,2,5,14,42,132,429,1430}
